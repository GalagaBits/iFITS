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

/// One row of the fitsfiles table.
nonisolated struct CatalogEntry: Identifiable, Hashable, Sendable {
    let id: Int64                                         // the row's number in the table
    let target, telescope, kind, archive, link: String    // link = the download_link column
    /// The hand-picked collection it's in ("JWST" or "Hubble"), or nil.
    var collection: String? = nil

    var isCube: Bool { kind == "cube" }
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
        
        defer { downloadProgress[entry.id] = nil }
        do {
            // URLSession saves the download to a temporary file; we move it to our folder.
            let (temporary, response) = try await URLSession.shared.download(from: url)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            try FileManager.default.createDirectory(at: downloadsFolder, withIntermediateDirectories: true)
            let file = downloadsFolder.appending(path: entry.fileName)
            try FileManager.default.moveItem(at: temporary, to: file)
            filesChanged += 1
            return file
        } catch {
            errorMessage = "Couldn't download \(entry.target): \(error.localizedDescription)"
            return nil
        }
    }

    /// Call after a downloaded file was moved to another folder ("Save to a Folder…").
    func fileMoved() { filesChanged += 1 }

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
    let sql = "SELECT rowid, target, telescope, kind, archive, download_link, collection FROM fitsfiles ORDER BY rowid DESC"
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
        entries.append(CatalogEntry(id: sqlite3_column_int64(statement, 0), target: text(1), telescope: text(2),
                                    kind: text(3), archive: text(4), link: text(5), collection: collection))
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

