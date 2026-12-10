//
//  ASDFFile.swift
//  iFITS Start
//
//  Reads an ASDF file: the "#ASDF" header, the YAML tree and the binary blocks, and finds the
//  n-dimensional arrays (images and cubes) in the tree.
//

import Foundation
import UniformTypeIdentifiers
import Yams

/// ASDF file names and type.
nonisolated enum ASDFFileName {
    /// Must match the identifier under Imported Type Identifiers in Info.plist.
    static let type = UTType(importedAs: "org.asdf-format.asdf", conformingTo: .data)

    /// "image.asdf"
    static func matches(_ name: String) -> Bool {
        (name as NSString).pathExtension.lowercased() == "asdf"
    }

    /// Whether the bytes start with "#ASDF" (every ASDF file does).
    static func isASDF(_ data: Data) -> Bool {
        data.count >= 5 && data.prefix(5).elementsEqual("#ASDF".utf8)
    }

    /// Whether the file at `url` starts with "#ASDF" (reads only the first 5 bytes).
    static func isASDF(url: URL) -> Bool {
        guard let handle = try? FileHandle(forReadingFrom: url) else { return false }
        defer { try? handle.close() }
        return isASDF((try? handle.read(upToCount: 5)) ?? Data())
    }
}

/// One node of the YAML tree: a scalar, a mapping (keys in file order) or a sequence, with its tag
/// ("tag:stsci.edu:asdf/core/ndarray-1.0.0", …, empty when there's none).
nonisolated struct ASDFNode: Sendable {
    struct Entry: Sendable {
        let key: String
        let value: ASDFNode
    }

    var tag = ""
    /// Scalar text; `isPlain` is false for quoted strings (which are never numbers).
    var text: String?
    var isPlain = false
    var entries: [Entry]?
    var items: [ASDFNode]?

    subscript(key: String) -> ASDFNode? { entries?.first { $0.key == key }?.value }

    func hasTag(_ part: String) -> Bool { tag.contains(part) }

    var isNull: Bool {
        if entries != nil || items != nil { return false }
        guard let text else { return true }
        return isPlain && ["", "~", "null", "Null", "NULL"].contains(text)
    }

    var bool: Bool? {
        guard isPlain, let text else { return nil }
        switch text {
        case "true", "True", "TRUE": return true
        case "false", "False", "FALSE": return false
        default: return nil
        }
    }

    var int: Int? {
        guard isPlain, let text else { return nil }
        return Int(text.hasPrefix("+") ? String(text.dropFirst()) : text)
    }

    var double: Double? {
        guard isPlain, let text else { return nil }
        switch text.lowercased() {
        case ".inf", "+.inf": return .infinity
        case "-.inf": return -.infinity
        case ".nan": return .nan
        default: return Double(text)
        }
    }

    init() {}

    /// From Yams' composed tree.
    init(_ node: Yams.Node) {
        switch node {
        case .scalar(let s):
            tag = s.tag.description
            text = s.string
            isPlain = s.style == .plain || s.style == .any
        case .mapping(let m):
            tag = m.tag.description
            entries = m.map { Entry(key: $0.key.string ?? "", value: ASDFNode($0.value)) }
        case .sequence(let q):
            tag = q.tag.description
            items = q.map { ASDFNode($0) }
        default:
            break
        }
    }
}

/// One binary block: where its data is in the file.
nonisolated struct ASDFBlock: Sendable {
    /// Offset of the block's magic token.
    let start: Int
    /// Offset of its first data byte.
    let dataStart: Int
    let usedSize: Int
    let allocatedSize: Int
    /// Size of the data once decompressed (= usedSize when not compressed).
    let dataSize: Int
    /// "zlib", "bzp2", "lz4", or "" when not compressed.
    let compression: String
    let streamed: Bool

    /// Offset just past the block (and its unused allocated space).
    var end: Int { dataStart + allocatedSize }
}

/// An ndarray of the tree, and how to read it.
nonisolated struct ASDFArray: Sendable {
    /// Where it is in the tree: "data", "roman/err", "fits/1", …
    let path: String
    /// "float32", "uint16", …
    let datatype: String
    let littleEndian: Bool
    /// numpy order: the last axis varies fastest (x).
    let shape: [Int]
    /// Block number, or nil for inline data.
    let source: Int?
    /// Inline data, flattened (little-endian float64).
    let inline: Data?
    let offset: Int
    /// Bytes between elements along each axis (nil = packed, C order).
    let strides: [Int]?
    /// Values equal to this are missing (NaN).
    let mask: Double?
    /// Physical unit (from a quantity wrapping the array), or "".
    let unit: String
    /// The header of the FITS HDU this array came from (a `fits` object in the tree), if any:
    /// [keyword, value, comment] sequences.
    let fitsHeader: [ASDFNode]?

    /// Bytes per element, or nil for types iFITS can't read (strings, structured).
    var itemSize: Int? { ASDFArray.itemSizes[datatype] }

    static let itemSizes: [String: Int] = [
        "int8": 1, "uint8": 1, "bool8": 1,
        "int16": 2, "uint16": 2, "float16": 2,
        "int32": 4, "uint32": 4, "float32": 4,
        "int64": 8, "uint64": 8, "float64": 8
    ]

    /// Strides actually used: the given ones, or packed C order.
    var byteStrides: [Int] {
        if let strides, strides.count == shape.count { return strides }
        var out = [Int](repeating: 0, count: shape.count)
        var step = itemSize ?? 1
        for axis in stride(from: shape.count - 1, through: 0, by: -1) {
            out[axis] = step
            step *= shape[axis]
        }
        return out
    }
}

nonisolated struct ASDFFile: Sendable {
    let data: Data
    let tree: ASDFNode
    /// The tree's text: from the start of the file to just after its "..." end line.
    let treeEnd: Int
    let blocks: [ASDFBlock]
    /// Where the first block starts (the file's end when there are none): the tree's padding ends here.
    let firstBlockStart: Int

    static let blockMagic: [UInt8] = [0xD3, 0x42, 0x4C, 0x4B]      // "\323BLK"

    init(data: Data) throws {
        guard ASDFFileName.isASDF(data) else { throw ASDFError("This isn't an ASDF file.") }
        let data = data.startIndex == 0 ? data : Data(data)
        self.data = data

        // The tree ends at the first "..." line before the first block. (The magic token can't be in
        // the YAML text: 0xD3 followed by "B" isn't valid UTF-8.)
        let magic = data.range(of: Data(ASDFFile.blockMagic))?.lowerBound
        let searchEnd = magic ?? data.count
        let ends = ["\n...\n", "\n...\r\n"].compactMap {
            data.range(of: Data($0.utf8), in: 0..<searchEnd)?.upperBound
        }
        treeEnd = ends.min() ?? searchEnd
        firstBlockStart = magic ?? data.count

        var blocks: [ASDFBlock] = []
        var offset = magic ?? data.count
        data.withUnsafeBytes { (raw: UnsafeRawBufferPointer) in
            func u16(_ o: Int) -> Int { Int(UInt16(bigEndian: raw.loadUnaligned(fromByteOffset: o, as: UInt16.self))) }
            func u32(_ o: Int) -> UInt32 { UInt32(bigEndian: raw.loadUnaligned(fromByteOffset: o, as: UInt32.self)) }
            func u64(_ o: Int) -> Int { Int(clamping: UInt64(bigEndian: raw.loadUnaligned(fromByteOffset: o, as: UInt64.self))) }
            while offset + 54 <= raw.count, raw[offset..<(offset + 4)].elementsEqual(ASDFFile.blockMagic) {
                let headerSize = u16(offset + 4)
                guard headerSize >= 48 else { break }
                let flags = u32(offset + 6)
                let codec = String(decoding: raw[(offset + 10)..<(offset + 14)].filter { $0 != 0 }, as: UTF8.self)
                let dataStart = offset + 6 + headerSize
                guard dataStart <= raw.count else { break }
                let streamed = flags & 1 != 0
                let allocated = streamed ? raw.count - dataStart : u64(offset + 14)
                let used = streamed ? raw.count - dataStart : u64(offset + 22)
                let size = streamed ? used : u64(offset + 30)
                guard used <= allocated, allocated <= raw.count - dataStart else { break }
                blocks.append(ASDFBlock(start: offset, dataStart: dataStart, usedSize: used, allocatedSize: allocated,
                                        dataSize: size, compression: codec, streamed: streamed))
                offset = dataStart + allocated
            }
        }
        self.blocks = blocks

        let text = String(decoding: data[0..<treeEnd], as: UTF8.self)
        guard let node = try Yams.compose(yaml: text) else { throw ASDFError("The ASDF file has no tree.") }
        tree = ASDFNode(node)
    }

    /// The block `source` refers to (negative numbers count from the end).
    func block(_ source: Int) -> ASDFBlock? {
        let i = source < 0 ? blocks.count + source : source
        return blocks.indices.contains(i) ? blocks[i] : nil
    }

    /// The bytes of a block, decompressed if it's compressed (nil if that isn't possible).
    func blockData(_ source: Int) -> Data? {
        guard let b = block(source) else { return nil }
        let stored = data[b.dataStart..<(b.dataStart + b.usedSize)]
        if b.compression.isEmpty { return stored }
        return try? ASDFCompression.decompress(stored, codec: b.compression, size: b.dataSize)
    }

    // MARK: Arrays

    /// Every ndarray in the tree, in tree order (iFITS's own `ifits` entry left out).
    var arrays: [ASDFArray] {
        var out: [ASDFArray] = []
        walk(tree, path: "", unit: "", fitsHeader: nil, into: &out)
        return out
    }

    private func walk(_ node: ASDFNode, path: String, unit: String, fitsHeader: [ASDFNode]?,
                      into out: inout [ASDFArray]) {
        func join(_ key: String) -> String { path.isEmpty ? key : path + "/" + key }

        if node.hasTag("core/ndarray") {
            if let array = makeArray(node, path: path, unit: unit, fitsHeader: fitsHeader) { out.append(array) }
            return
        }
        // A quantity: an array (its "value") with a unit.
        if node.hasTag("unit/quantity"), let value = node["value"] {
            let u = node["unit"]?.text ?? ""
            walk(value, path: path, unit: u, fitsHeader: nil, into: &out)
            return
        }
        // A FITS file stored in the tree: a list of HDUs, each with a header and maybe data.
        if node.hasTag("fits/fits"), let hdus = node.items {
            for (i, hdu) in hdus.enumerated() {
                if let data = hdu["data"] {
                    walk(data, path: join(String(i)), unit: "", fitsHeader: hdu["header"]?.items ?? [], into: &out)
                }
            }
            return
        }
        // A WCS (gwcs) or transform holds small coefficient arrays, not images.
        if node.hasTag("gwcs/") || node.hasTag("transform/") { return }
        if let entries = node.entries {
            for e in entries where !(path.isEmpty && e.key == ASDFYAML.ifitsKey) {
                walk(e.value, path: join(e.key), unit: "", fitsHeader: nil, into: &out)
            }
        } else if let items = node.items {
            for (i, item) in items.enumerated() {
                walk(item, path: join(String(i)), unit: "", fitsHeader: nil, into: &out)
            }
        }
    }

    private func makeArray(_ node: ASDFNode, path: String, unit: String, fitsHeader: [ASDFNode]?) -> ASDFArray? {
        // Inline data: nested lists of numbers, stored here as little-endian float64.
        if let inlineNode = node["data"], inlineNode.items != nil {
            var values: [Double] = []
            var shape: [Int] = []
            func flatten(_ n: ASDFNode, depth: Int) {
                if let items = n.items {
                    if shape.count == depth { shape.append(items.count) }
                    for item in items { flatten(item, depth: depth + 1) }
                } else {
                    values.append(n.double ?? n.bool.map { $0 ? 1 : 0 } ?? .nan)
                }
            }
            flatten(inlineNode, depth: 0)
            guard values.count == shape.reduce(1, *) else { return nil }
            let bytes = values.withUnsafeBufferPointer { Data(buffer: $0) }
            return ASDFArray(path: path, datatype: "float64", littleEndian: true, shape: shape, source: nil,
                             inline: bytes, offset: 0, strides: nil, mask: node["mask"]?.double,
                             unit: unit, fitsHeader: fitsHeader)
        }

        guard let source = node["source"]?.int, let datatype = node["datatype"]?.text,
              let size = ASDFArray.itemSizes[datatype], let shapeItems = node["shape"]?.items else { return nil }
        let offset = node["offset"]?.int ?? 0
        let strides = node["strides"]?.items?.compactMap(\.int)
        // A streamed array's first length is "*": whatever fills the block.
        var shape = shapeItems.map { $0.int ?? -1 }
        if shape.first == -1, shape.dropFirst().allSatisfy({ $0 > 0 }), let b = block(source) {
            let row = shape.dropFirst().reduce(size, *)
            shape[0] = row > 0 ? (b.dataSize - offset) / row : 0
        }
        guard shape.allSatisfy({ $0 >= 0 }) else { return nil }
        return ASDFArray(path: path, datatype: datatype, littleEndian: node["byteorder"]?.text == "little",
                         shape: shape, source: source, inline: nil, offset: offset, strides: strides,
                         mask: node["mask"]?.double, unit: unit, fitsHeader: fitsHeader)
    }

    /// Whether the array can be read: inline, or in a block with a known compression and every
    /// element inside the block. (Checked without decompressing anything.)
    func canRead(_ array: ASDFArray) -> Bool {
        if array.inline != nil { return true }
        guard let source = array.source, let size = array.itemSize, let b = block(source),
              ASDFCompression.supported.contains(b.compression) else { return false }
        // The lowest and highest bytes any element touches must be inside the block.
        var low = array.offset, high = array.offset
        for (n, s) in zip(array.shape, array.byteStrides) where n > 0 {
            if s >= 0 { high += (n - 1) * s } else { low += (n - 1) * s }
        }
        return array.shape.allSatisfy({ $0 > 0 }) && low >= 0 && high + size <= b.dataSize
    }

    /// The array's bytes (its whole block, decompressed if needed), or nil if it can't be read.
    func bytes(of array: ASDFArray) -> Data? {
        guard canRead(array) else { return nil }
        if let inline = array.inline { return inline }
        return array.source.flatMap(blockData)
    }
}

nonisolated struct ASDFError: LocalizedError {
    let message: String
    init(_ message: String) { self.message = message }
    var errorDescription: String? { message }
}
