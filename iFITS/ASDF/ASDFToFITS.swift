//
//  ASDFToFITS.swift
//  iFITS Start
//
//  Turns an ASDF file into a FITS file, so every iFITS feature (cubes, spectra, AR, header,
//  regions, statistics, SNR) works on ASDF images and cubes unchanged.
//

import Foundation
import Synchronization

/// Writes the arrays of an ASDF file as a FITS file:
/// • Every array of 2 or more dimensions becomes an image HDU (the first one the primary HDU),
///   named (EXTNAME) by its place in the tree: "data", "roman/err", … Axes are reversed (numpy's
///   last axis is NAXIS1) and values are written big-endian, so planes stay where they were.
///   Types FITS doesn't have are converted: uint16 / uint32 with BZERO, int8 to int16, float16
///   to float32, uint64 to float64; masked values become NaN (float32 / float64).
/// • Arrays from a `fits` object in the tree keep their FITS header. Other arrays get the tree's
///   FITS-style WCS keywords (CTYPE1, CRVAL1, PC1_1, …, e.g. from a `wcsinfo` entry) and the unit
///   of a quantity as BUNIT.
/// • Each image HDU has its tree path in ASDFPATH, so iFITS shows "roman/data" (not "HDU 1").
///   The tree's metadata isn't copied into the FITS header: the header window shows the tree
///   itself (see ASDFMetadata).
/// • The `ifits` entry becomes the APPLE_PENCIL_ANNOTATIONS and DS9_REGIONS extensions.
/// lz4 and zlib compressed blocks are decompressed (see ASDFCompression).
nonisolated enum ASDFToFITS {
    /// The file's bytes as FITS: a FITS file memory-mapped as it is, an ASDF file converted to a
    /// temporary FITS file first (and memory-mapped from there). Conversions are reused while the
    /// ASDF file hasn't changed, so scanning and then opening a file converts it once.
    static func fitsData(contentsOf url: URL) throws -> Data {
        let data = try Data(contentsOf: url, options: .mappedIfSafe)
        guard ASDFFileName.isASDF(data) else { return data }

        // (Not URL.resourceValues: a URL keeps those cached, so a file just saved would look unchanged.)
        let attributes = try? FileManager.default.attributesOfItem(atPath: url.path)
        let modified = (attributes?[.modificationDate] as? Date)?.timeIntervalSince1970 ?? 0
        let key = "\(url.standardizedFileURL.path)|\(modified)|\(data.count)"
        if let cached = cache.withLock({ $0.first { $0.key == key }?.url }),
           let mapped = try? Data(contentsOf: cached, options: .mappedIfSafe) {
            return mapped
        }

        let manager = FileManager.default
        let folder = manager.temporaryDirectory.appendingPathComponent("ASDF-\(UUID().uuidString)", isDirectory: true)
        try manager.createDirectory(at: folder, withIntermediateDirectories: true)
        let fitsURL = folder.appendingPathComponent((url.lastPathComponent as NSString).deletingPathExtension + ".fits")
        try convert(ASDFFile(data: data), to: fitsURL)

        // Keep the last few conversions; delete older ones (a file still open keeps its data: it's
        // memory-mapped).
        let keep = cache.withLock { list -> [URL] in
            list.removeAll { $0.key == key }
            list.append((key, fitsURL))
            if list.count > 3 { list.removeFirst(list.count - 3) }
            return list.map { $0.url.deletingLastPathComponent() }
        }
        for old in (try? manager.contentsOfDirectory(at: manager.temporaryDirectory, includingPropertiesForKeys: nil)) ?? []
        where old.lastPathComponent.hasPrefix("ASDF-") && old.hasDirectoryPath
            && !keep.contains(where: { $0.standardizedFileURL == old.standardizedFileURL }) {
            try? manager.removeItem(at: old)
        }
        return try Data(contentsOf: fitsURL, options: .mappedIfSafe)
    }

    private static let cache = Mutex<[(key: String, url: URL)]>([])

    // MARK: Converting

    static func convert(_ file: ASDFFile, to url: URL) throws {
        // Images and cubes, each once (the same block can be both `data` and a FITS HDU's data:
        // then the one with a FITS header is used, in the first one's place).
        var images: [ASDFArray] = []
        var seen: [String: Int] = [:]
        var unknownCompression: String?
        for a in file.arrays where a.shape.count >= 2 && a.itemSize != nil {
            guard file.canRead(a) else {
                if let codec = a.source.flatMap(file.block)?.compression,
                   !ASDFCompression.supported.contains(codec) { unknownCompression = codec }
                continue
            }
            let key = a.inline != nil ? "inline " + a.path
                : "\(a.source ?? 0) \(a.offset) \(a.shape) \(a.datatype) \(a.byteStrides) \(a.littleEndian)"
            if let i = seen[key] {
                if images[i].fitsHeader == nil && a.fitsHeader != nil { images[i] = a }
            } else {
                seen[key] = images.count
                images.append(a)
            }
        }
        guard !images.isEmpty else {
            throw ASDFError(unknownCompression.map { "The ASDF file's arrays are compressed with “\($0)”, which iFITS can't read yet." }
                ?? "The ASDF file has no image or cube (no array with 2 or more dimensions).")
        }

        // A `fits` object whose first HDU has no data: that's the primary header.
        let fitsPrimary = file.tree.entries?.first { $0.value.hasTag("fits/fits") }?.value.items?.first
        let primaryHeader = fitsPrimary.flatMap { ($0["data"]?.isNull ?? true) ? $0["header"]?.items : nil }

        let wcs = wcsCards(file.tree)

        guard FileManager.default.createFile(atPath: url.path, contents: nil) else {
            throw ASDFError("Couldn't create \(url.lastPathComponent).")
        }
        let handle = try FileHandle(forWritingTo: url)
        defer { try? handle.close() }

        if let primaryHeader {
            var cards = [FITSImageWriter.bool("SIMPLE", true, "Standard FITS file"),
                         FITSImageWriter.int("BITPIX", 8, "No data"),
                         FITSImageWriter.int("NAXIS", 0, "No data"),
                         FITSImageWriter.bool("EXTEND", true, "Extensions follow")]
            cards += copiedCards(primaryHeader, dropping: FITSImageWriter.layoutKeywords)
            try handle.write(contentsOf: FITSImageWriter.headerData(cards))
        }
        for (i, array) in images.enumerated() {
            try write(array, of: file, primary: i == 0 && primaryHeader == nil, wcs: wcs, to: handle)
        }

        // iFITS's annotations and regions.
        let ifits = file.tree[ASDFYAML.ifitsKey]
        var drawing: Data?
        if let node = ifits?["annotations"], let source = node["source"]?.int,
           let bytes = file.blockData(source), let count = node["shape"]?.items?.first?.int {
            let start = bytes.startIndex + (node["offset"]?.int ?? 0)
            if start >= bytes.startIndex, start + count <= bytes.endIndex { drawing = Data(bytes[start..<(start + count)]) }
        }
        let regions = ifits?["regions"]?.items?.compactMap(\.text) ?? []
        try handle.write(contentsOf: FITSAnnotationStore.extensionHDUs(drawing: drawing, regionLines: regions))
    }

    // MARK: One image HDU

    /// How an array is stored in FITS: BITPIX, BZERO for unsigned types, and whether the bytes
    /// can be copied as they are (just put in big-endian order).
    private static func layout(_ a: ASDFArray) -> (bitpix: Int, bzero: Double?, copy: Bool) {
        let masked = a.mask != nil
        switch a.datatype {
        case "uint8", "bool8": return masked ? (-32, nil, false) : (8, nil, true)
        case "int16": return masked ? (-32, nil, false) : (16, nil, true)
        case "int32": return masked ? (-64, nil, false) : (32, nil, true)
        case "int64": return masked ? (-64, nil, false) : (64, nil, true)
        case "float32": return (-32, nil, !masked)
        case "float64": return (-64, nil, !masked)
        case "int8": return masked ? (-32, nil, false) : (16, nil, false)
        case "uint16": return masked ? (-32, nil, false) : (16, 32768, false)
        case "uint32": return masked ? (-64, nil, false) : (32, 2_147_483_648, false)
        case "float16": return (-32, nil, false)
        default: return (-64, nil, false)            // uint64
        }
    }

    private static func write(_ a: ASDFArray, of file: ASDFFile, primary: Bool, wcs: [String],
                              to handle: FileHandle) throws {
        guard let source = file.bytes(of: a), let size = a.itemSize else { return }
        let (bitpix, bzero, copy) = layout(a)
        let axes = Array(a.shape.reversed())

        // Header.
        var cards: [String] = [primary ? FITSImageWriter.bool("SIMPLE", true, "Standard FITS file")
                                       : FITSImageWriter.string("XTENSION", "IMAGE", "Image extension"),
                               FITSImageWriter.int("BITPIX", bitpix, "From ASDF \(a.datatype)"),
                               FITSImageWriter.int("NAXIS", axes.count, "Number of axes")]
        for (i, n) in axes.enumerated() { cards.append(FITSImageWriter.int("NAXIS\(i + 1)", n, "Length of axis \(i + 1)")) }
        cards += primary ? [FITSImageWriter.bool("EXTEND", true, "Extensions may follow")]
                         : [FITSImageWriter.int("PCOUNT", 0, "No extra parameters"), FITSImageWriter.int("GCOUNT", 1, "One group")]
        let fitsHeader = a.fitsHeader ?? []
        let fitsKeys = Set(fitsHeader.compactMap { $0.items?.first?.text?.uppercased() })
        if let bzero {
            cards += [FITSImageWriter.real("BZERO", bzero, "Unsigned \(a.datatype) values"),
                      FITSImageWriter.real("BSCALE", 1, "")]
        } else {
            // The FITS header's own scaling (BLANK only while the values stay integers).
            let scaling: Set<String> = bitpix > 0 ? ["BSCALE", "BZERO", "BLANK"] : ["BSCALE", "BZERO"]
            cards += fitsHeader.filter { scaling.contains($0.items?.first?.text?.uppercased() ?? "") }.flatMap(card)
        }
        if !fitsKeys.contains("EXTNAME") { cards.append(FITSImageWriter.string("EXTNAME", a.path, "Place in the ASDF tree")) }
        cards.append(FITSImageWriter.string("ASDFPATH", a.path, "Place in the ASDF tree"))
        if a.fitsHeader != nil {
            cards += copiedCards(fitsHeader, dropping: FITSImageWriter.layoutKeywords)
        } else {
            if !a.unit.isEmpty { cards.append(FITSImageWriter.string("BUNIT", a.unit, "Unit")) }
            cards += wcs.filter { !a.unit.isEmpty ? FITSHDUList.keyword(of: $0) != "BUNIT" : true }
        }
        try handle.write(contentsOf: FITSImageWriter.headerData(cards))

        // Data, one row (last numpy axis) at a time.
        let shape = a.shape, strides = a.byteStrides
        let rowLength = shape[shape.count - 1], rowStride = strides[strides.count - 1]
        let rows = shape.dropLast().reduce(1, *)
        let outSize = abs(bitpix) / 8
        let mask = a.mask
        var index = [Int](repeating: 0, count: shape.count - 1)
        var buffer = Data()
        buffer.reserveCapacity(8 << 20)
        var written = 0

        try source.withUnsafeBytes { (raw: UnsafeRawBufferPointer) in
            guard let base = raw.baseAddress else { return }
            var row = [UInt8](repeating: 0, count: rowLength * outSize)
            for _ in 0..<rows {
                var start = a.offset
                for (i, s) in zip(index, strides) { start += i * s }
                row.withUnsafeMutableBytes { out in
                    guard let dst = out.baseAddress else { return }
                    for j in 0..<rowLength {
                        let src = base + start + j * rowStride
                        let o = dst + j * outSize
                        if copy {
                            for b in 0..<size { o.storeBytes(of: src.load(fromByteOffset: a.littleEndian ? size - 1 - b : b, as: UInt8.self),
                                                             toByteOffset: b, as: UInt8.self) }
                        } else {
                            var v = value(src, a.datatype, little: a.littleEndian)
                            if let mask, v == mask { v = .nan }
                            store(v, bitpix: bitpix, bzero: bzero, at: o)
                        }
                    }
                }
                buffer.append(contentsOf: row)
                if buffer.count >= 8 << 20 {
                    try handle.write(contentsOf: buffer)
                    written += buffer.count
                    buffer.removeAll(keepingCapacity: true)
                }
                // Next row: count up the leading indices like an odometer.
                var axis = index.count - 1
                while axis >= 0 {
                    index[axis] += 1
                    if index[axis] < shape[axis] { break }
                    index[axis] = 0
                    axis -= 1
                }
            }
        }
        written += buffer.count
        buffer.append(FITSImageWriter.dataPadding(for: written))
        try handle.write(contentsOf: buffer)
    }

    /// One element as a Double.
    private static func value(_ p: UnsafeRawPointer, _ type: String, little: Bool) -> Double {
        func u16() -> UInt16 { let v = p.loadUnaligned(as: UInt16.self); return little ? UInt16(littleEndian: v) : UInt16(bigEndian: v) }
        func u32() -> UInt32 { let v = p.loadUnaligned(as: UInt32.self); return little ? UInt32(littleEndian: v) : UInt32(bigEndian: v) }
        func u64() -> UInt64 { let v = p.loadUnaligned(as: UInt64.self); return little ? UInt64(littleEndian: v) : UInt64(bigEndian: v) }
        switch type {
        case "int8": return Double(Int8(bitPattern: p.load(as: UInt8.self)))
        case "uint8", "bool8": return Double(p.load(as: UInt8.self))
        case "int16": return Double(Int16(bitPattern: u16()))
        case "uint16": return Double(u16())
        case "float16": return Double(Float16(bitPattern: u16()))
        case "int32": return Double(Int32(bitPattern: u32()))
        case "uint32": return Double(u32())
        case "float32": return Double(Float(bitPattern: u32()))
        case "int64": return Double(Int64(bitPattern: u64()))
        case "uint64": return Double(u64())
        default: return Double(bitPattern: u64())    // float64
        }
    }

    /// Writes `v` big-endian as BITPIX `bitpix` (stored value = v − BZERO).
    private static func store(_ v: Double, bitpix: Int, bzero: Double?, at o: UnsafeMutableRawPointer) {
        let z = bzero ?? 0
        func int(_ d: Double) -> Int64 { d.isFinite ? Int64(clamping: Int64(exactly: d.rounded()) ?? 0) : 0 }
        switch bitpix {
        case 8: o.storeBytes(of: UInt8(clamping: int(v)), as: UInt8.self)
        case 16: o.storeBytes(of: Int16(clamping: int(v - z)).bigEndian, as: Int16.self)
        case 32: o.storeBytes(of: Int32(clamping: int(v - z)).bigEndian, as: Int32.self)
        case 64: o.storeBytes(of: int(v).bigEndian, as: Int64.self)
        case -32: o.storeBytes(of: Float(v).bitPattern.bigEndian, as: UInt32.self)
        default: o.storeBytes(of: v.bitPattern.bigEndian, as: UInt64.self)
        }
    }

    // MARK: Header cards

    /// FITS cards from a `fits` header's [keyword, value, comment] entries, except `dropping` and
    /// NAXISn (they're written fresh).
    private static func copiedCards(_ entries: [ASDFNode], dropping: Set<String>) -> [String] {
        entries.filter {
            let k = $0.items?.first?.text?.uppercased() ?? ""
            return !dropping.contains(k) && !(k.hasPrefix("NAXIS") && Int(k.dropFirst(5)) != nil)
        }.flatMap(card)
    }

    /// One [keyword, value, comment] entry as FITS card(s).
    private static func card(_ entry: ASDFNode) -> [String] {
        guard let items = entry.items, let key = items.first?.text?.uppercased() else { return [] }
        let value = items.count > 1 ? items[1] : nil
        let comment = items.count > 2 ? items[2].text ?? "" : ""
        if ["COMMENT", "HISTORY", ""].contains(key) || value == nil {
            return FITSImageWriter.text(key, value?.text ?? comment)
        }
        guard let value else { return [] }
        if key.count > 8 {
            return [FITSImageWriter.card("HIERARCH \(key) = \(value.text ?? "")" + (comment.isEmpty ? "" : " / " + comment))]
        }
        if let b = value.bool { return [FITSImageWriter.bool(key, b, comment)] }
        if let i = value.int { return [FITSImageWriter.int(key, i, comment)] }
        if let d = value.double { return [FITSImageWriter.real(key, d, comment)] }
        return [FITSImageWriter.string(key, value.isNull ? "" : value.text ?? "", comment)]
    }

    /// FITS WCS keywords anywhere in the tree (outside arrays and FITS headers), first one wins.
    private static func wcsCards(_ tree: ASDFNode) -> [String] {
        let pattern = try? Regex("^((CTYPE|CUNIT|CRVAL|CRPIX|CDELT|CROTA)[1-9]|(PC|CD)[1-9]_[1-9]|"
            + "LONPOLE|LATPOLE|RADESYS|EQUINOX|SPECSYS|RESTFRQ|RESTWAV|VELREF|WCSAXES|BUNIT)$")
        var found: [String: String] = [:]
        var order: [String] = []
        func visit(_ node: ASDFNode) {
            if node.hasTag("core/ndarray") || node.hasTag("fits/fits") || node.hasTag("gwcs/") || node.hasTag("transform/") { return }
            for e in node.entries ?? [] {
                let k = e.key.uppercased()
                if e.value.entries == nil, e.value.items == nil, found[k] == nil,
                   let pattern, (try? pattern.wholeMatch(in: k)) != nil, let c = card(ASDFNode.entry(k, e.value)).first {
                    found[k] = c
                    order.append(k)
                }
                visit(e.value)
            }
            for item in node.items ?? [] { visit(item) }
        }
        visit(tree)
        return order.compactMap { found[$0] }
    }
}

extension ASDFNode {
    /// A [keyword, value] entry, for turning a tree value into a FITS card.
    nonisolated static func entry(_ key: String, _ value: ASDFNode) -> ASDFNode {
        var keyNode = ASDFNode()
        keyNode.text = key
        var node = ASDFNode()
        node.items = [keyNode, value]
        return node
    }
}
