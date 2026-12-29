//
//  CatalogViews.swift
//  iFITS
//
//  The catalog's screens:
//  - CatalogScreen: the tabs (Home, Images, Cubes, Search). On iPad the tab bar floats at the
//    top; on iPhone it sits at the bottom.
//  - CatalogHome: the JWST and Hubble collections, Recents in a sideways row, then every file.
//  - CollectionSheet: a collection's hand-picked files, in a sheet.
//  - CatalogList / CatalogSearch: the Images, Cubes and Search tabs.
//  - CatalogDownloads: the Downloads tab (swipe or Select to remove downloaded files).
//  - CatalogDetail: one file, with Get / Open, Save to a Folder…, share, and its details.
//  - CatalogCard / CollectionCard / CatalogRow / CatalogThumbnail: the small pieces they share.
//

import SwiftUI

// MARK: - Tabs

struct CatalogScreen: View {
    let store: CatalogStore
    var onClose: () -> Void            // back to the viewer
    var onOpen: (URL) -> Void          // open a downloaded file in the viewer

    var body: some View {
        TabView {
            Tab("Home", systemImage: "house") {
                tabStack { CatalogHome(store: store, onOpen: onOpen) }
            }
            Tab("Images", systemImage: "photo") {
                tabStack { CatalogList(entries: store.entries.filter { !$0.isCube }).navigationTitle("Images") }
            }
            Tab("Cubes", systemImage: "cube") {
                tabStack { CatalogList(entries: store.entries.filter(\.isCube)).navigationTitle("Cubes") }
            }
            Tab("Downloads", systemImage: "arrow.down.circle") {
                tabStack { CatalogDownloads(store: store) }
            }
            Tab(role: .search) {
                tabStack { CatalogSearch(store: store) }
            }
        }
        .onAppear { store.load() }        // read the catalog when the screen appears
        .alert("Catalog", isPresented: Binding(get: { store.errorMessage != nil },
                                               set: { _ in store.errorMessage = nil })) {
            Button("OK") { }
        } message: {
            Text(store.errorMessage ?? "")
        }
    }

    /// Wraps a tab's content in navigation: the back-to-the-viewer button, and the detail page
    /// that opens when you tap an entry.
    private func tabStack<Content: View>(@ViewBuilder _ content: () -> Content) -> some View {
        NavigationStack {
            content()
                .toolbar {
                    ToolbarItem(placement: .topBarLeading) {
                        Button("Viewer", systemImage: "chevron.backward", action: onClose)
                    }
                }
                .navigationDestination(for: CatalogEntry.self) { entry in
                    CatalogDetail(entry: entry, store: store, onOpen: onOpen)
                }
        }
    }
}

// MARK: - Home tab

/// The JWST and Hubble collections, Recents (or, before you've looked at anything, the newest
/// files) in a sideways row, then a list of every file.
struct CatalogHome: View {
    let store: CatalogStore
    let onOpen: (URL) -> Void

    /// The collection whose sheet is open (nil when none is).
    @State private var openCollection: CatalogCollection?

    var body: some View {
        let recents = store.recentEntries
        let row = recents.isEmpty ? Array(store.entries.prefix(10)) : recents

        List {
            if !store.entries.isEmpty {
                Section("Collections") {
                    ScrollView(.horizontal) {
                        HStack(spacing: 14) {
                            ForEach(CatalogCollection.allCases) { collection in
                                Button { openCollection = collection } label: {
                                    CollectionCard(collection: collection,
                                                   count: store.entries(in: collection).count)
                                }
                                .buttonStyle(.plain)
                            }
                        }
                        .padding(.vertical, 4)
                    }
                    .scrollIndicators(.hidden)
                }
            }
            if !row.isEmpty {
                Section(recents.isEmpty ? "New in the Catalog" : "Recents") {
                    ScrollView(.horizontal) {
                        HStack(spacing: 14) {
                            ForEach(row) { entry in
                                NavigationLink(value: entry) { CatalogCard(entry: entry) }
                                    .buttonStyle(.plain)
                            }
                        }
                        .padding(.vertical, 4)
                    }
                    .scrollIndicators(.hidden)
                }
            }
            Section("All Files") {
                ForEach(store.entries) { entry in
                    NavigationLink(value: entry) { CatalogRow(entry: entry) }
                }
            }
        }
        .overlay {
            if store.entries.isEmpty {
                ContentUnavailableView("No Catalog", systemImage: "books.vertical")
            }
        }
        .navigationTitle("FITS Catalog")
        .sheet(item: $openCollection) { collection in
            CollectionSheet(collection: collection, store: store, onOpen: onOpen)
        }
    }
}

/// A collection's hand-picked files in a sheet. Tapping one opens its detail page inside the
/// sheet; Open closes the sheet and the catalog, then opens the file in the viewer.
struct CollectionSheet: View {
    let collection: CatalogCollection
    let store: CatalogStore
    let onOpen: (URL) -> Void

    @Environment(\.dismiss) private var dismiss

    var body: some View {
        NavigationStack {
            CatalogList(entries: store.entries(in: collection))
                .navigationTitle(collection.title)
                .toolbar {
                    ToolbarItem(placement: .confirmationAction) {
                        Button("Done", systemImage: "checkmark") { dismiss() }
                    }
                }
                .navigationDestination(for: CatalogEntry.self) { entry in
                    CatalogDetail(entry: entry, store: store) { url in
                        dismiss()
                        onOpen(url)
                    }
                }
        }
        // The catalog's alert can't show over this sheet, so download problems show here.
        .alert("Catalog", isPresented: Binding(get: { store.errorMessage != nil },
                                               set: { _ in store.errorMessage = nil })) {
            Button("OK") { }
        } message: {
            Text(store.errorMessage ?? "")
        }
    }
}

// MARK: - Images, Cubes and Search tabs

/// A list of entries; tapping one opens its detail page.
struct CatalogList: View {
    let entries: [CatalogEntry]

    var body: some View {
        List(entries) { entry in
            NavigationLink(value: entry) { CatalogRow(entry: entry) }
        }
        .overlay {
            if entries.isEmpty {
                ContentUnavailableView("Nothing Here Yet", systemImage: "sparkles")
            }
        }
    }
}

/// The downloaded files. Swipe a row left to remove it, or tap Select to remove several.
struct CatalogDownloads: View {
    let store: CatalogStore
    /// The ids of the rows you've ticked while selecting.
    @State private var selection = Set<Int64>()
    /// Whether the list shows its tick circles (.active) or not (.inactive).
    @State private var editMode = EditMode.inactive

    var body: some View {
        List(store.downloadedEntries, selection: $selection) { entry in
            NavigationLink(value: entry) { CatalogRow(entry: entry) }
                .swipeActions {
                    Button("Remove", systemImage: "trash", role: .destructive) { store.remove(entry) }
                }
        }
        .environment(\.editMode, $editMode)      // the list follows our editMode
        .overlay {
            if store.downloadedEntries.isEmpty {
                ContentUnavailableView("No Downloads", systemImage: "arrow.down.circle")
            }
        }
        .navigationTitle("Downloads")
        .toolbar {
            ToolbarItemGroup(placement: .topBarTrailing) {
                if editMode.isEditing {
                    Button("Remove", systemImage: "trash", role: .destructive) {
                        store.downloadedEntries.filter { selection.contains($0.id) }.forEach(store.remove)
                        editMode = .inactive
                    }
                    .disabled(selection.isEmpty)
                }
                Button(editMode.isEditing ? "Done" : "Select") {
                    editMode = editMode.isEditing ? .inactive : .active
                    selection = []
                }
            }
        }
    }
}

/// Search by object, telescope or archive.
struct CatalogSearch: View {
    let store: CatalogStore
    @State private var text = ""

    var body: some View {
        CatalogList(entries: text.isEmpty ? store.entries : store.entries.filter {
            "\($0.target) \($0.telescope) \($0.archive) \($0.collection ?? "")".localizedCaseInsensitiveContains(text)
        })
        .searchable(text: $text, prompt: "Objects, telescopes, archives")
        .navigationTitle("Search")
    }
}

// MARK: - One entry

/// One file: a preview with Get / Open on it, then its details. On iPad (wide) they sit side
/// by side; on iPhone (narrow) they're stacked.
struct CatalogDetail: View {
    let entry: CatalogEntry
    let store: CatalogStore
    let onOpen: (URL) -> Void

    @Environment(\.horizontalSizeClass) private var sizeClass
    /// A downloaded file waiting to be moved to a folder you pick ("Save to a Folder…").
    @State private var fileToMove: URL?

    var body: some View {
        // Side by side when wide, stacked when narrow.
        let layout = sizeClass == .regular
            ? AnyLayout(HStackLayout(alignment: .top, spacing: 32))
            : AnyLayout(VStackLayout(alignment: .leading, spacing: 20))

        ScrollView {
            layout {
                CatalogThumbnail(entry: entry)
                    .aspectRatio(1, contentMode: .fit)
                    .frame(maxWidth: 460)
                    .overlay(alignment: .topTrailing) { getButton.padding() }
                details
                    .frame(maxWidth: .infinity, alignment: .leading)
            }
            .padding()
        }
        .navigationTitle(entry.target)
        .navigationBarTitleDisplayMode(.inline)
        .toolbar {
            // Share the download link (Messages, Mail, AirDrop…).
            if let url = entry.url { ShareLink(item: url) }
        }
        .onAppear { store.recordViewed(entry) }
        // The system's "move to a folder" picker, shown when fileToMove is set.
        .fileMover(isPresented: Binding(get: { fileToMove != nil }, set: { if !$0 { fileToMove = nil } }),
                   file: fileToMove) { _ in
            store.fileMoved()
        }
    }

    /// Open (already downloaded), a spinner (downloading), or Get (not downloaded).
    /// Tap Get to download into iFITS's Catalog folder; hold it for "Save to a Folder…".
    @ViewBuilder
    private var getButton: some View {
        if let file = store.localFile(for: entry) {
            Button("Open", systemImage: "scope") { onOpen(file) }
                .buttonStyle(.borderedProminent)
        } else if let progress = store.downloadProgress[entry.id] {
            ProgressView(progress)                    // updates by itself as the download goes
                .progressViewStyle(RingProgressStyle())
        } else {
            Menu {
                Button("Save to a Folder…", systemImage: "folder") {
                    Task { fileToMove = await store.download(entry) }
                }
            } label: {
                Label("Get", systemImage: "arrow.down.circle")
            } primaryAction: {
                Task { await store.download(entry) }
            }
            .buttonStyle(.borderedProminent)
        }
    }

    /// The entry's details from the catalog table.
    private var details: some View {
        VStack(alignment: .leading, spacing: 12) {
            Text(entry.target)
                .font(.largeTitle.bold())
            Text(entry.fileName)
                .font(.headline)
                .foregroundStyle(.secondary)
                .textSelection(.enabled)
            LabeledContent("Type", value: entry.kindName)
            LabeledContent("Telescope", value: entry.telescope)
            LabeledContent("Archive", value: entry.archive)
            if entry.size != nil { LabeledContent("Size", value: entry.sizeText) }
        }
    }
}

// MARK: - Shared pieces

/// A card in the Recents row: preview, target, type, archive.
struct CatalogCard: View {
    let entry: CatalogEntry

    var body: some View {
        HStack(spacing: 12) {
            CatalogThumbnail(entry: entry)
                .frame(width: 88, height: 88)
            VStack(alignment: .leading, spacing: 4) {
                Text(entry.target).font(.headline).lineLimit(2)
                Text(entry.kindName).foregroundStyle(.secondary)
                Text(entry.archive).foregroundStyle(.secondary)
            }
            .font(.subheadline)
            .frame(width: 150, alignment: .leading)
        }
        .padding(10)
        .background(.background.secondary, in: .rect(cornerRadius: 22))
    }
}

/// A card for a collection on the Home tab: a telescope tile, its name and how many files it has.
struct CollectionCard: View {
    let collection: CatalogCollection
    let count: Int

    var body: some View {
        HStack(spacing: 12) {
            RoundedRectangle(cornerRadius: 16, style: .continuous)
                .fill(LinearGradient(colors: [collection == .jwst ? .orange : .blue, .black],
                                     startPoint: .topLeading, endPoint: .bottomTrailing))
                .overlay {
                    // Fills the square and stays centered; clipShape trims the sides that stick out.
                    Image(uiImage: UIImage(named: collection == .jwst ? "collection_jwst.jpg" : "collection_hubble.jpg") ?? UIImage())
                        .resizable()
                        .scaledToFill()
                }
                .frame(width: 88, height: 88)
                .clipShape(.rect(cornerRadius: 16, style: .continuous))
            VStack(alignment: .leading, spacing: 4) {
                Text(collection.title).font(.headline)
                Text(collection.subtitle).foregroundStyle(.secondary).lineLimit(2)
                Text("\(count) files").foregroundStyle(.secondary)
            }
            .font(.subheadline)
            .frame(width: 150, alignment: .leading)
        }
        .padding(10)
        .background(.background.secondary, in: .rect(cornerRadius: 22))
        .contentShape(.rect(cornerRadius: 22))
    }
}

/// A row in the lists: preview, target, type and telescope.
struct CatalogRow: View {
    let entry: CatalogEntry

    var body: some View {
        HStack(spacing: 12) {
            CatalogThumbnail(entry: entry)
                .frame(width: 56, height: 56)
            VStack(alignment: .leading) {
                Text(entry.target).font(.headline)
                Text([entry.kindName, entry.telescope, entry.sizeText].filter { !$0.isEmpty }.joined(separator: ", "))
                    .font(.subheadline)
                    .foregroundStyle(.secondary)
            }
        }
    }
}

/// The entry's preview image (from Catalog/Previews). Without one, a dark tile with a symbol
/// (sparkles for an image, a cube for a 3D cube).
struct CatalogThumbnail: View {
    let entry: CatalogEntry

    var body: some View {
        RoundedRectangle(cornerRadius: 16, style: .continuous)
            .fill(LinearGradient(colors: [entry.isCube ? .orange : .indigo, .black],
                                 startPoint: .topLeading, endPoint: .bottomTrailing))
            .overlay {
                // UIImage(named:) finds the file in the app and keeps it in memory for reuse.
                if let name = entry.preview, let image = UIImage(named: name) {
                    Image(uiImage: image)
                        .resizable()
                        .scaledToFill()
                } else {
                    Image(systemName: entry.isCube ? "cube.transparent" : "sparkles")
                        .resizable()
                        .scaledToFit()
                        .foregroundStyle(.white.opacity(0.85))
                        .frame(maxWidth: 110)
                        .padding(18)
                }
            }
            .clipShape(.rect(cornerRadius: 16, style: .continuous))
    }
}

/// Draws a ProgressView as a ring that fills clockwise from the top.
struct RingProgressStyle: ProgressViewStyle {
    func makeBody(configuration: Configuration) -> some View {
        Circle()
            .trim(from: 0, to: configuration.fractionCompleted ?? 0)   // 0.0 to 1.0 of the circle
            .stroke(.tint, style: StrokeStyle(lineWidth: 4, lineCap: .round))
            .rotationEffect(.degrees(-90))                             // start at 12 o'clock
            .background(Circle().stroke(.secondary.opacity(0.3), lineWidth: 4))  // faint track
            .frame(width: 28, height: 28)
    }
}
