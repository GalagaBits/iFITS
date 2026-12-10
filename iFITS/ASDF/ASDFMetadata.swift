//
//  ASDFMetadata.swift
//  iFITS Start
//
//  An ASDF file's metadata (its YAML tree) as rows for the header window.
//

import Foundation

/// ASDF files have no FITS header: their metadata is the YAML tree. The header window shows it as
/// one row per value, keyed by its place in the tree:
///
///   Key                               Value                     Type
///   roman/meta/exposure/start_time    2026-04-03T10:12:05.123   time
///   roman/meta/instrument/detector    WFI02
///   roman/data                        float32 array, 4088 × 4088
///
/// Arrays and WCS objects are summarized in one row instead of listing their contents.
nonisolated enum ASDFMetadata {
    /// Rows for the file at `url`, or nil if it isn't an ASDF file. Only the tree is read.
    static func rows(contentsOf url: URL) -> [FITSHeaderCard]? {
        guard ASDFFileName.isASDF(url: url),
              let data = try? Data(contentsOf: url, options: .mappedIfSafe),
              let file = try? ASDFFile(data: data) else { return nil }
        return rows(of: file.tree)
    }

    static func rows(of tree: ASDFNode) -> [FITSHeaderCard] {
        var rows: [FITSHeaderCard] = []
        add(tree, path: "", to: &rows)
        return rows
    }

    private static let maxRows = 10_000

    private static func add(_ node: ASDFNode, path: String, to rows: inout [FITSHeaderCard]) {
        guard rows.count < maxRows else { return }
        func row(_ value: String) {
            rows.append(FITSHeaderCard(id: rows.count, keyword: path, value: value, comment: typeName(node.tag),
                                       isValue: true, isString: !node.isPlain))
        }
        func child(_ key: String) -> String { path.isEmpty ? key : path + "/" + key }

        if node.hasTag("core/ndarray") {
            let shape = node["shape"]?.items?.compactMap(\.text).joined(separator: " × ") ?? ""
            row("\(node["datatype"]?.text ?? "") array, \(shape)")
        } else if node.hasTag("unit/quantity"), let value = node["value"], value.entries == nil, value.items == nil {
            row("\(value.text ?? "") \(node["unit"]?.text ?? "")")       // "12.5 s"
        } else if node.hasTag("gwcs/") || node.hasTag("transform/") || node.hasTag("fits/fits") {
            row(node.hasTag("gwcs/") ? "World coordinate system" : node.hasTag("fits/fits") ? "FITS file" : "Transform")
        } else if let entries = node.entries {
            for e in entries where !(path.isEmpty && e.key == ASDFYAML.ifitsKey) {
                add(e.value, path: child(e.key), to: &rows)
            }
        } else if let items = node.items {
            // A short list of plain values stays on one row: [F146, F158].
            let texts = items.compactMap { $0.entries == nil && $0.items == nil ? $0.text : nil }
            if texts.count == items.count, texts.joined(separator: ", ").count <= 80 {
                row("[" + texts.joined(separator: ", ") + "]")
            } else {
                for (i, item) in items.enumerated() { add(item, path: child(String(i)), to: &rows) }
            }
        } else {
            row(node.text ?? "null")
        }
    }

    /// "tag:stsci.edu:asdf/time/time-1.2.0" → "time"; nothing for plain YAML values.
    private static func typeName(_ tag: String) -> String {
        guard tag.count > 1, !tag.contains("yaml.org") else { return "" }     // "" or "!": no type
        let last = tag.split(separator: "/").last.map(String.init) ?? tag
        return last.split(separator: "-").first.map(String.init) ?? last
    }
}
