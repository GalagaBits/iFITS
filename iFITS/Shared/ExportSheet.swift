//
//  ExportSheet.swift
//  iFITS Start
//
//  "Export and Send", like Pages: choose a format (PNG or JPEG), see the result, then Share.
//  Used for the image (main window), spectra (dock and Spectra window) and the AR view.
//

import SwiftUI
import UIKit

enum ExportFormat: String, CaseIterable, Identifiable {
    case png, jpeg

    var id: Self { self }
    var title: String { self == .png ? "PNG" : "JPEG" }
    var detail: String {
        self == .png ? "Lossless; best for plots and figures." : "Smaller file; best for sending quickly."
    }
    var fileExtension: String { self == .png ? "png" : "jpg" }

    func encode(_ image: UIImage) -> Data? {
        self == .png ? image.pngData() : image.jpegData(compressionQuality: 0.92)
    }
}

/// The open file in another format (FITS ↔ ASDF), offered below the picture formats.
struct FileExport: Sendable {
    /// "ASDF File"
    let title: String
    let detail: String
    /// File name without extension.
    let fileName: String
    let fileExtension: String
    /// Writes the file at the given URL (called off the main thread).
    let write: @Sendable (URL) throws -> Void
}

/// What to export: a name for the file, and how to draw the picture (white background).
struct ExportRequest: Identifiable {
    let id = UUID()
    /// "Export Your Image", "Export Spectra", …
    let title: String
    /// File name without extension.
    let baseName: String
    /// The open file in another format, if offered.
    var file: FileExport? = nil
    /// Draws the picture (on the main thread).
    let render: @MainActor () -> UIImage?
}

struct ExportSheet: View {
    let request: ExportRequest
    var onClose: () -> Void

    @State private var format: ExportFormat?
    /// The file format (request.file) was chosen instead of a picture format.
    @State private var exportingFile = false
    @State private var image: UIImage?
    @State private var file: URL?
    @State private var failed = false
    @State private var sharer = SharePresenter()

    var body: some View {
        NavigationStack {
            Group {
                if let format {
                    exportPage(title: format.title, fileName: "\(request.baseName).\(format.fileExtension)")
                } else if exportingFile, let fileExport = request.file {
                    exportPage(title: fileExport.title, fileName: "\(fileExport.fileName).\(fileExport.fileExtension)")
                } else {
                    formatList
                }
            }
            .navigationTitle(format == nil && !exportingFile ? request.title : "Export")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .cancellationAction) {
                    Button(action: onClose) {
                        Image(systemName: "xmark")
                    }
                    .keyboardShortcut(.cancelAction)
                    .accessibilityLabel("Close")
                }
                if format != nil || exportingFile {
                    ToolbarItem(placement: .topBarLeading) {
                        Button {
                            withAnimation(.snappy) { reset() }
                        } label: {
                            Image(systemName: "chevron.backward")
                        }
                        .accessibilityLabel("Choose another format")
                    }
                }
            }
        }
        .tint(.orange)
    }

    // MARK: Pages

    private var formatList: some View {
        List {
            Section {
                ForEach(ExportFormat.allCases) { f in
                    formatRow(title: f.title, detail: f.detail) { choose(f) }
                }
            } header: {
                Text("Choose a format.")
                    .textCase(nil)
            }
            if let fileExport = request.file {
                Section {
                    formatRow(title: fileExport.title, detail: fileExport.detail) { chooseFile(fileExport) }
                } header: {
                    Text("Or save the file in another format.")
                        .textCase(nil)
                }
            }
        }
    }

    private func formatRow(title: String, detail: String, action: @escaping () -> Void) -> some View {
        Button(action: action) {
            HStack {
                VStack(alignment: .leading, spacing: 2) {
                    Text(title)
                        .foregroundStyle(.primary)
                    Text(detail)
                        .font(.caption)
                        .foregroundStyle(.secondary)
                }
                Spacer()
                Image(systemName: "chevron.forward")
                    .font(.footnote.weight(.semibold))
                    .foregroundStyle(.tertiary)
            }
            .contentShape(Rectangle())
        }
        .buttonStyle(.plain)
    }

    private func exportPage(title: String, fileName: String) -> some View {
        VStack(spacing: 18) {
            Spacer(minLength: 12)
            if let image {
                Image(uiImage: image)
                    .resizable()
                    .interpolation(.high)
                    .aspectRatio(contentMode: .fit)
                    .frame(maxWidth: 320, maxHeight: 260)
                    .shadow(color: .black.opacity(0.25), radius: 8, y: 2)
            } else if failed {
                Label("Couldn't make the \(title).", systemImage: "exclamationmark.triangle")
                    .foregroundStyle(.secondary)
            } else if exportingFile, file != nil {
                Image(systemName: "doc.fill")
                    .font(.system(size: 96))
                    .foregroundStyle(.secondary)
                    .frame(height: 200)
            } else {
                ProgressView()
                    .frame(height: 200)
            }
            Text(file?.lastPathComponent ?? fileName)
                .font(.headline)
                .lineLimit(2)
                .multilineTextAlignment(.center)
            Button {
                guard let file else { return }
                sharer.share([file]) { completed in
                    if completed { onClose() }
                }
            } label: {
                Text("Share")
                    .font(.headline)
                    .frame(maxWidth: 240)
            }
            .buttonStyle(.borderedProminent)
            .controlSize(.large)
            .disabled(file == nil)
            .background(ShareAnchor(presenter: sharer))
            Spacer(minLength: 12)
        }
        .padding(24)
        .frame(maxWidth: .infinity)
    }

    // MARK: Making the file

    private func choose(_ f: ExportFormat) {
        withAnimation(.snappy) { format = f }
        failed = false
        // Draw on the next turn of the run loop, so the page appears first.
        Task { @MainActor in
            guard let picture = request.render(), let data = f.encode(picture) else {
                failed = true
                return
            }
            let folder = FileManager.default.temporaryDirectory
                .appendingPathComponent("Export-\(UUID().uuidString)", isDirectory: true)
            let url = folder.appendingPathComponent("\(Self.safeName(request.baseName)).\(f.fileExtension)")
            do {
                try FileManager.default.createDirectory(at: folder, withIntermediateDirectories: true)
                try data.write(to: url, options: .atomic)
                image = picture
                file = url
            } catch {
                failed = true
            }
        }
    }

    /// Writes the open file in the other format (in the background: big files take a moment).
    private func chooseFile(_ fileExport: FileExport) {
        withAnimation(.snappy) { exportingFile = true }
        failed = false
        let folder = FileManager.default.temporaryDirectory
            .appendingPathComponent("Export-\(UUID().uuidString)", isDirectory: true)
        let url = folder.appendingPathComponent("\(Self.safeName(fileExport.fileName)).\(fileExport.fileExtension)")
        Task { @MainActor in
            let made = await Task.detached(priority: .userInitiated) { () -> Bool in
                do {
                    try FileManager.default.createDirectory(at: folder, withIntermediateDirectories: true)
                    try fileExport.write(url)
                    return true
                } catch {
                    return false
                }
            }.value
            guard exportingFile else { return }     // went back meanwhile
            if made { file = url } else { failed = true }
        }
    }

    private func reset() {
        format = nil
        exportingFile = false
        image = nil
        file = nil
        failed = false
    }

    /// A file name without characters that can't be in one.
    private static func safeName(_ name: String) -> String {
        let cleaned = name.replacingOccurrences(of: "/", with: "-").replacingOccurrences(of: ":", with: "-")
        return cleaned.isEmpty ? "iFITS Export" : cleaned
    }
}

/// White-background picture helpers for exports.
enum ExportImage {
    /// Draws `image` over white (transparent pixels become white), without smoothing pixels.
    static func onWhite(_ image: UIImage, size: CGSize, overlays: [UIImage] = []) -> UIImage {
        let format = UIGraphicsImageRendererFormat()
        format.scale = 1
        format.opaque = true
        return UIGraphicsImageRenderer(size: size, format: format).image { ctx in
            let rect = CGRect(origin: .zero, size: size)
            UIColor.white.setFill()
            ctx.fill(rect)
            ctx.cgContext.interpolationQuality = .none
            image.draw(in: rect)
            ctx.cgContext.interpolationQuality = .high
            for overlay in overlays { overlay.draw(in: rect) }
        }
    }
}
