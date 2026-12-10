//
//  ASDFAnnotationStore.swift
//  iFITS Start
//
//  Saves annotations and regions into an ASDF file: the `ifits` entry of the tree, with the
//  PencilKit drawing in a binary block at the end of the file.
//

import Foundation
import Yams

/// Saves into the open file: ASDF files here, FITS files with FITSAnnotationStore.
///
/// In an ASDF file, the tree gets an `ifits` entry (see ASDFYAML.ifitsEntry) and the drawing
/// goes into a binary block after the file's other blocks. Like FITS saving, the image data is
/// left alone whenever possible: the new tree is written over the old one when it fits in the
/// tree's space (its text plus padding), and only the drawing block at the end is replaced. When
/// the tree has grown past that space, the file is written again once, with room to spare
/// (64 KB of padding), so later saves fit in place.
nonisolated enum ASDFAnnotationStore {
    private static let spareRoom = 65_536

    /// Returns true if the file changed.
    static func saveInPlace(at url: URL, drawing: Data?, regionLines: [String]) throws -> Bool {
        guard ASDFFileName.isASDF(url: url) else {
            return try FITSAnnotationStore.saveInPlace(at: url, drawing: drawing, regionLines: regionLines)
        }
        let drawing = drawing.flatMap { $0.isEmpty ? nil : $0 }

        // Plan the change while the file is memory-mapped; the map is gone before the file changes.
        enum Plan { case unchanged, inPlace(head: Data, cut: Int, tail: Data), rewrite(URL) }
        let plan: Plan = try {
            let mapped = try Data(contentsOf: url, options: .alwaysMapped)
            let file = try ASDFFile(data: mapped)

            // The old drawing block is replaced when it's the last block (iFITS always puts it there).
            var kept = file.blocks
            if let source = file.tree[ASDFYAML.ifitsKey]?["annotations"]?["source"]?.int,
               (source < 0 ? kept.count + source : source) == kept.count - 1 {
                kept.removeLast()
            }
            if kept.contains(where: \.streamed) {
                throw ASDFError("iFITS can't save into an ASDF file with a streamed array.")
            }

            let oldText = String(decoding: mapped[0..<file.treeEnd], as: UTF8.self)
            var text = ASDFYAML.removingIfits(from: oldText)
            text += ASDFYAML.ifitsEntry(drawingSource: drawing == nil ? nil : kept.count,
                                        drawingSize: drawing?.count ?? 0, regionLines: regionLines,
                                        ndarrayVersion: ASDFYAML.ndarrayVersion(in: oldText))
            text += "...\n"
            guard (try? Yams.compose(yaml: text)) != nil else {
                throw ASDFError("iFITS couldn't add its annotations to this file's ASDF tree.")
            }
            let tree = Data(text.utf8)
            let tail = drawing.map { ASDFYAML.blockHeader(size: $0.count) + $0 } ?? Data()
            let keptEnd = kept.last?.end ?? file.firstBlockStart

            if kept.isEmpty || tree.count <= file.firstBlockStart {
                // The tree fits: pad it with spaces to where the blocks start.
                let space = kept.isEmpty ? tree.count : file.firstBlockStart
                let head = tree + Data(repeating: UInt8(ascii: " "), count: space - tree.count)
                let cut = kept.isEmpty ? space : keptEnd
                if mapped.count == cut + tail.count, mapped[0..<space] == head, mapped[cut...] == tail {
                    return .unchanged
                }
                return .inPlace(head: head, cut: cut, tail: tail)
            }

            // The tree has grown past the blocks: write the whole file again, in a temporary file.
            let temp = FileManager.default.temporaryDirectory.appendingPathComponent("ASDF-save-\(UUID().uuidString).asdf")
            guard FileManager.default.createFile(atPath: temp.path, contents: nil) else {
                throw ASDFError("Couldn't make a temporary file to save into.")
            }
            let handle = try FileHandle(forWritingTo: temp)
            defer { try? handle.close() }
            try handle.write(contentsOf: tree + Data(repeating: UInt8(ascii: " "), count: spareRoom))
            try copy(mapped, file.firstBlockStart..<keptEnd, to: handle)
            try handle.write(contentsOf: tail)
            return .rewrite(temp)
        }()

        switch plan {
        case .unchanged:
            return false
        case .inPlace(let head, let cut, let tail):
            let handle = try FileHandle(forWritingTo: url)
            defer { try? handle.close() }
            try handle.seek(toOffset: 0)
            try handle.write(contentsOf: head)
            try handle.truncate(atOffset: UInt64(cut))      // drop the old drawing block and block index
            try handle.seekToEnd()
            if !tail.isEmpty { try handle.write(contentsOf: tail) }
            try handle.synchronize()
            return true
        case .rewrite(let temp):
            defer { try? FileManager.default.removeItem(at: temp) }
            // Written into the same file (not replaced), so it works with access to just this file.
            let source = try Data(contentsOf: temp, options: .alwaysMapped)
            let handle = try FileHandle(forWritingTo: url)
            defer { try? handle.close() }
            try handle.truncate(atOffset: 0)
            try copy(source, 0..<source.count, to: handle)
            try handle.synchronize()
            return true
        }
    }

    /// Writes `range` of `data` 8 MB at a time.
    private static func copy(_ data: Data, _ range: Range<Int>, to handle: FileHandle) throws {
        var start = range.lowerBound
        while start < range.upperBound {
            let end = min(start + (8 << 20), range.upperBound)
            try handle.write(contentsOf: data[start..<end])
            start = end
        }
    }
}
