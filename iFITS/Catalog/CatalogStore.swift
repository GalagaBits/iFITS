//
//  CatalogStore.swift
//  iFITS
//
//  The FITS catalog's data:
//  1. reads the fitsfiles table of catalog.sqlite, which ships inside the app, with SQLite
//     (built into iOS),
//  2. remembers which entries you looked at (Recents),
//  3. downloads the FITS files the catalog lists (those stay online).
//

import Foundation
import SQLite3        // Apple's built-in copy of SQLite
import Observation    // @Observable: views update when the store's properties change

import BackgroundTasks

/// One row of the fitsfiles table.
nonisolated struct CatalogEntry: Identifiable, Hashable, Sendable {
    let id: Int64                                         // the row's number in the table
    let target, telescope, kind, archive, link: String    // link = the download_link column
    /// The hand-picked collection it's in ("JWST" or "Hubble"), or nil.
    var collection: String? = nil
    /// The file's size in bytes (the size_bytes column), or nil if it isn't known.
    var size: Int64? = nil
    /// The preview image's file name in Catalog/Previews (the preview column), or nil if it has none.
    var preview: String? = nil

    var isCube: Bool { kind == "cube" }
    /// The size as text, e.g. "125.3 MB" ("" if it isn't known).
    var sizeText: String { size?.formatted(.byteCount(style: .file)) ?? "" }
    var kindName: String { isCube ? "3D cube" : "Image" }

    /// The download link as a URL. iOS only downloads https links, so http becomes https.
    var url: URL? { URL(string: link.replacingOccurrences(of: "http://", with: "https://")) }
    
    /// The file's name: everything after the last "/" in the link, e.g. "HorseHead.fits".
    /// For MAST links that's the name at the end of "?uri=mast:JWST/product/….fits".
    var fileName: String { (link as NSString).lastPathComponent }
}

/// A hand-picked collection on the Home tab. The raw value is what the collection column holds.
nonisolated enum CatalogCollection: String, CaseIterable, Identifiable, Sendable {
    case jwst = "JWST"
    case hubble = "Hubble"

    var id: Self { self }
    var title: String { self == .jwst ? "James Webb" : "Hubble" }
    var subtitle: String { self == .jwst ? "Infrared images and cubes" : "Visible and infrared images" }
}

@Observable
final class CatalogStore {
    /// Every catalog entry, newest first.
    private(set) var entries: [CatalogEntry] = []
    
    /// The progress of each download that's running (by id). No entry = not downloading.
    private(set) var downloadProgress: [Int64: Progress] = [:]
    
    private var urlTasks: [Int64: URLSessionTask] = [:]
    
    
    /// Download links of the entries you looked at, newest first. Saved between launches.
    private(set) var recents = UserDefaults.standard.stringArray(forKey: "catalogRecents") ?? []
    /// A problem to show in an alert (nil when there's none).
    var errorMessage: String?
    /// Goes up after each download or move, so the views check `localFile(for:)` again.
    private var filesChanged = 0

    /// The catalog database that ships inside the app (Catalog/catalog.sqlite).
    private let bundledCatalog = Bundle.main.url(forResource: "catalog", withExtension: "sqlite")
    /// Downloaded FITS files go here: Files › On My iPad › iFITS › Catalog.
    private let downloadsFolder = URL.documentsDirectory.appending(path: "Catalog")

    /// The entries in Recents, in the order you looked at them.
    var recentEntries: [CatalogEntry] {
        recents.compactMap { link in entries.first { $0.link == link } }
    }

    /// The hand-picked entries in a collection, in the order they were added.
    func entries(in collection: CatalogCollection) -> [CatalogEntry] {
        entries.filter { $0.collection == collection.rawValue }.reversed()
    }

    // MARK: The catalog

    /// Reads the catalog database that ships inside the app.
    func load() {
        guard let bundledCatalog else {
            errorMessage = "The catalog is missing from the app."
            return
        }
        do {
            entries = try readCatalog(at: bundledCatalog)
        } catch {
            errorMessage = "Couldn't read the catalog."
        }
    }

    /// Remembers an entry you looked at: moves it to the front of Recents (10 at most).
    func recordViewed(_ entry: CatalogEntry) {
        recents.removeAll { $0 == entry.link }
        recents = Array(([entry.link] + recents).prefix(10))
        UserDefaults.standard.set(recents, forKey: "catalogRecents")
    }

    // MARK: FITS files

    /// The downloaded copy of an entry's FITS file, or nil if it isn't downloaded.
    func localFile(for entry: CatalogEntry) -> URL? {
        _ = filesChanged                     // reading this makes views re-check after a download
        let file = downloadsFolder.appending(path: entry.fileName)
        return exists(file) ? file : nil
    }

    /// Downloads an entry's FITS file into Documents › Catalog and returns where it is
    /// (or nil if it failed). A file that's already downloaded isn't downloaded again.
    @discardableResult
    func download(_ entry: CatalogEntry) async -> URL? {
        if let file = localFile(for: entry) { return file }
        guard let url = entry.url else { return nil }

        let progress = Progress(totalUnitCount: 1)
        downloadProgress[entry.id] = progress
        defer { downloadProgress[entry.id] = nil; urlTasks[entry.id] = nil }   // also forget the download
        keepRunningInBackground(entry, progress: progress)                     // ask iOS to keep us running

        // When the download starts, make its progress count toward ours, and remember the download.
        let watcher = DownloadWatcher { task in
            progress.addChild(task.progress, withPendingUnitCount: 1)
            Task { @MainActor in self.urlTasks[entry.id] = task }
        }
        do {
            // URLSession saves the download to a temporary file; we move it to our folder.
            // `delegate: watcher` lets the watcher see the download when it starts.
            let (temporary, response) = try await URLSession.shared.download(from: url, delegate: watcher)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            try FileManager.default.createDirectory(at: downloadsFolder, withIntermediateDirectories: true)
            let file = downloadsFolder.appending(path: entry.fileName)
            try FileManager.default.moveItem(at: temporary, to: file)
            filesChanged += 1
            return file
        } catch {
            print("⚠️ Download failed: \(error)")
            if (error as? URLError)?.code == .cancelled { return nil }        // tapped stop: no alert
            errorMessage = "Couldn't download \(entry.target): \(error.localizedDescription)"
            return nil
        }
    }

    /// Asks iOS to keep the app running until this download is done, and to show
    /// its progress and MB on the Lock Screen and in the Dynamic Island.
    private func keepRunningInBackground(_ entry: CatalogEntry, progress: Progress) {
        // A unique name for this task. It must start with the name in Info.plist.
        let name = "galasity.iFITS.catalogDownload.\(UUID().uuidString)"

        // What to do once iOS starts the task:
        _ = BGTaskScheduler.shared.register(forTaskWithIdentifier: name, using: .main) { task in
            guard let task = task as? BGContinuedProcessingTask else { return }
            task.progress.totalUnitCount = 1
            task.progress.addChild(progress, withPendingUnitCount: 1)  // the card's ring follows ours
            task.expirationHandler = {                                 // stop button cancels the download
                print("⚠️ iOS stopped the background task")
                progress.cancel()
            }

            // Once a second until the download is over:
            Task {
                while self.downloadProgress[entry.id] != nil {
                    // Show the MB, e.g. "4.2 MB of 244.3 MB".
                    if let download = self.urlTasks[entry.id], download.countOfBytesExpectedToReceive > 0 {
                        let done = download.countOfBytesReceived.formatted(.byteCount(style: .file))
                        let total = download.countOfBytesExpectedToReceive.formatted(.byteCount(style: .file))
                        task.updateTitle(task.title, subtitle: "\(done) of \(total)")
                    }
                    try? await Task.sleep(for: .seconds(1))
                }
                // Tell iOS we're done. It worked if the file now exists.
                task.setTaskCompleted(success: self.localFile(for: entry) != nil)
            }
        }

        // Ask iOS to start the task now. The title and subtitle appear on the card.
        let request = BGContinuedProcessingTaskRequest(identifier: name,
                                                       title: "Downloading \(entry.target)",
                                                       subtitle: entry.fileName)
        // `submit` works on iOS 26 (the newer `submitTaskRequest` needs iOS 27).
        do {
            try BGTaskScheduler.shared.submit(request)
        } catch {
            print("Background download didn't start: \(error)")
        }
    }

    /// Call after a downloaded file was moved to another folder ("Save to a Folder…").
    func fileMoved() { filesChanged += 1 }

    /// The entries whose FITS file is downloaded (the Downloads tab).
    var downloadedEntries: [CatalogEntry] { entries.filter { localFile(for: $0) != nil } }

    /// Deletes an entry's downloaded file from the app (it stays in the catalog).
    func remove(_ entry: CatalogEntry) {
        if let file = localFile(for: entry) { try? FileManager.default.removeItem(at: file) }
        filesChanged += 1                    // views re-check which files are downloaded
    }

    /// Whether a file exists. (`path(percentEncoded: false)` keeps spaces as spaces, as in
    /// "Application Support".)
    private func exists(_ url: URL) -> Bool {
        FileManager.default.fileExists(atPath: url.path(percentEncoded: false))
    }
}

// MARK: - SQLite

/// Reads every row of the fitsfiles table, newest first.
/// SQLite is a C library, so this uses its C functions directly: open the file, prepare the
/// SQL statement, step through the result rows, then finalize and close.
func readCatalog(at url: URL) throws -> [CatalogEntry] {
    var database: OpaquePointer?       // the open database file
    var statement: OpaquePointer?      // the prepared SQL statement
    defer {
        sqlite3_finalize(statement)    // always clean up, even after an error
        sqlite3_close(database)
    }

    // rowid is the row number SQLite gives every row (newest = highest).
    let sql = "SELECT rowid, target, telescope, kind, archive, download_link, collection, size_bytes, preview FROM fitsfiles ORDER BY rowid DESC"
    guard sqlite3_open_v2(url.path(percentEncoded: false), &database, SQLITE_OPEN_READONLY, nil) == SQLITE_OK,
          sqlite3_prepare_v2(database, sql, -1, &statement, nil) == SQLITE_OK else {
        throw CocoaError(.fileReadCorruptFile)
    }

    /// The text in column `column` of the current row ("" if it's empty).
    func text(_ column: Int32) -> String {
        sqlite3_column_text(statement, column).map { String(cString: $0) } ?? ""
    }

    var entries: [CatalogEntry] = []
    while sqlite3_step(statement) == SQLITE_ROW {      // one loop per row
        // collection is NULL for files that aren't in a hand-picked collection.
        let collection = sqlite3_column_type(statement, 6) == SQLITE_NULL ? nil : text(6)
        // size_bytes is NULL when the size isn't known.
        let size = sqlite3_column_type(statement, 7) == SQLITE_NULL ? nil : sqlite3_column_int64(statement, 7)
        let preview = sqlite3_column_type(statement, 8) == SQLITE_NULL ? nil : text(8)
        entries.append(CatalogEntry(id: sqlite3_column_int64(statement, 0), target: text(1), telescope: text(2),
                                    kind: text(3), archive: text(4), link: text(5), collection: collection,
                                    size: size, preview: preview))
    }
    return entries
}

// Progress circle bar

/// URLSession calls `didCreateTask` when it starts a download. We use that to reach the
/// download's built-in `Progress` object.

nonisolated final class DownloadWatcher: NSObject, URLSessionTaskDelegate {
    let onStart: @Sendable (URLSessionTask) -> Void
    init(onStart: @escaping @Sendable (URLSessionTask) -> Void) { self.onStart = onStart }

    func urlSession(_ session: URLSession, didCreateTask task: URLSessionTask) { onStart(task) }
}

