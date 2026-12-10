//
//  FITSToASDF.swift
//  iFITS Start
//
//  Writes a FITS file as an ASDF file, and the YAML pieces iFITS writes into ASDF trees.
//

import Foundation

/// Bits of ASDF text and binary that iFITS writes.
nonisolated enum ASDFYAML {
    /// The top-level key holding iFITS's annotations and regions.
    static let ifitsKey = "ifits"

    static let fileStart = """
        #ASDF 1.0.0
        #ASDF_STANDARD 1.5.0
        %YAML 1.1
        %TAG ! tag:stsci.edu:asdf/
        --- !core/asdf-1.1.0

        """

    /// A single-quoted YAML string (always a string, never a number or true/false).
    static func quoted(_ s: String) -> String {
        let clean = String(s.unicodeScalars.map { $0.value < 32 || $0.value == 127 ? "?" : Character($0) })
        return "'" + clean.replacingOccurrences(of: "'", with: "''") + "'"
    }

    /// A YAML 1.1 float ("1.0e-05": a dot and a signed exponent, so every reader sees a float).
    static func number(_ d: Double) -> String {
        if d.isNaN { return ".nan" }
        if d.isInfinite { return d > 0 ? ".inf" : "-.inf" }
        let parts = "\(d)".lowercased().split(separator: "e", maxSplits: 1).map(String.init)
        var mantissa = parts[0]
        if !mantissa.contains(".") { mantissa += ".0" }
        guard parts.count == 2 else { return mantissa }
        let exponent = parts[1].hasPrefix("-") || parts[1].hasPrefix("+") ? parts[1] : "+" + parts[1]
        return mantissa + "e" + exponent
    }

    /// An ndarray in a binary block, in flow style.
    static func ndarray(source: Int, datatype: String, shape: [Int]) -> String {
        "!core/ndarray-1.0.0 {source: \(source), datatype: \(datatype), byteorder: big, "
            + "shape: [\(shape.map(String.init).joined(separator: ", "))]}"
    }

    /// The `ifits` entry: the PencilKit drawing (PKDrawing.dataRepresentation) as a uint8 array in
    /// block `drawingSource`, and one DS9 region line per item (image pixel coordinates). Empty when
    /// there's nothing to save. The tag is written in full, so it's right in any ASDF tree.
    /// - ndarrayVersion: the ndarray tag version of the file's ASDF Standard (see ndarrayVersion(in:)).
    static func ifitsEntry(drawingSource: Int?, drawingSize: Int, regionLines: [String],
                           ndarrayVersion: String = "1.0.0") -> String {
        guard drawingSource != nil || !regionLines.isEmpty else { return "" }
        var s = ifitsKey + ":\n"
        if let drawingSource {
            s += "  annotations: !<tag:stsci.edu:asdf/core/ndarray-\(ndarrayVersion)> {source: \(drawingSource), "
                + "datatype: uint8, byteorder: big, shape: [\(drawingSize)]}\n"
        }
        if !regionLines.isEmpty {
            s += "  regions:\n"
            for line in regionLines { s += "  - " + quoted(line) + "\n" }
        }
        return s
    }

    /// The ndarray tag version a tree's ASDF Standard uses: "1.1.0" from Standard 1.6 on (where
    /// "1.0.0" isn't read any more), "1.0.0" before.
    static func ndarrayVersion(in text: String) -> String {
        if text.contains("core/ndarray-1.1.0") { return "1.1.0" }
        if text.contains("core/ndarray-1.0.0") { return "1.0.0" }
        guard let line = text.split(separator: "\n").first(where: { $0.hasPrefix("#ASDF_STANDARD ") }) else { return "1.0.0" }
        let parts = line.dropFirst("#ASDF_STANDARD ".count).split(separator: ".").compactMap { Int($0.trimmingCharacters(in: .whitespaces)) }
        return parts.count >= 2 && (parts[0], parts[1]) >= (1, 6) ? "1.1.0" : "1.0.0"
    }

    /// `text` (a tree) without its `ifits` entry and its "..." end line.
    static func removingIfits(from text: String) -> String {
        var lines = text.components(separatedBy: "\n")
        if let end = lines.lastIndex(where: { $0.trimmingCharacters(in: .whitespacesAndNewlines) == "..." }) {
            lines.removeSubrange(end...)
        }
        // The entry runs from "ifits:" to the next line that starts in column 1.
        if let start = lines.firstIndex(where: { $0.hasPrefix(ifitsKey + ":") }) {
            var stop = start + 1
            while stop < lines.count, lines[stop].first.map({ $0 == " " || $0 == "\r" }) ?? true { stop += 1 }
            lines.removeSubrange(start..<stop)
        }
        while let last = lines.last, last.trimmingCharacters(in: .whitespacesAndNewlines).isEmpty {
            lines.removeLast()
        }
        return lines.joined(separator: "\n") + "\n"
    }

    /// An uncompressed block's header for `size` bytes of data (no checksum: all zeros).
    static func blockHeader(size: Int) -> Data {
        var d = Data(ASDFFile.blockMagic)
        func append<T: FixedWidthInteger>(_ v: T) { withUnsafeBytes(of: v.bigEndian) { d.append(contentsOf: $0) } }
        append(UInt16(48))              // header size after this field
        append(UInt32(0))               // flags
        d.append(Data(count: 4))        // compression: none
        append(UInt64(size))            // allocated
        append(UInt64(size))            // used
        append(UInt64(size))            // data size
        d.append(Data(count: 16))       // checksum
        return d
    }
}

/// Writes a FITS file as ASDF: every HDU goes into a `fits` object (header cards as
/// [keyword, value, comment], image data as ndarrays in binary blocks, kept big-endian), which
/// astropy and asdf read back as a FITS file. Like astropy, the arrays hold the values themselves:
/// unsigned data stored with BZERO (uint16, uint32, uint64) is written as unsigned integers. The first unscaled 2-D (or more)
/// image is also the top-level `data` array. iFITS's annotation and region extensions become the
/// `ifits` entry.
nonisolated enum FITSToASDF {
    static func write(fits: Data, to url: URL) throws {
        let fits = fits.startIndex == 0 ? fits : Data(fits)
        let hdus = FITSHDUList.scan(fits)
        guard !hdus.isEmpty else { throw ASDFError("This isn't a FITS file.") }
        let ours: Set<String> = [FITSAnnotationStore.extensionName, FITSAnnotationStore.regionExtensionName]
        let drawing = FITSAnnotationStore.readDrawingData(from: fits).flatMap { $0.isEmpty ? nil : $0 }
        let regions = FITSAnnotationStore.readRegionText(from: fits)?
            .components(separatedBy: "\n").filter { !$0.isEmpty } ?? []

        let version = Bundle.main.infoDictionary?["CFBundleShortVersionString"] as? String ?? ""
        var yaml = ASDFYAML.fileStart
        yaml += "asdf_library: !core/software-1.0.0 {author: iFITS, homepage: 'https://github.com/GalagaBits/iFITS', "
            + "name: iFITS, version: \(ASDFYAML.quoted(version))}\n"
        var fitsYAML = "fits: !fits/fits-1.0.0\n"
        var mainArray: String?
        /// Bytes of each block in the FITS file, and the size of the values whose sign bit flips
        /// (unsigned data), or 0.
        var blocks: [(range: Range<Int>, flip: Int)] = []

        for hdu in hdus where !ours.contains(hdu.extname.uppercased()) {
            fitsYAML += "- header:\n"
            for (i, text) in hdu.cards.enumerated() {
                let card = FITSHeaderCard.parse(text, index: i)
                if card.keyword.isEmpty && card.comment.isEmpty { continue }      // blank card
                fitsYAML += "  - " + cardYAML(card) + "\n"
            }
            if var datatype = datatype(hdu) {
                // Unsigned data: stored value + 2^(bits − 1), which is the stored value with its sign bit flipped.
                let flip = hdu.bscale == 1 && hdu.bitpix > 8 && hdu.bzero == pow(2, Double(hdu.bitpix - 1)) ? hdu.bitpix / 8 : 0
                if flip > 0 { datatype = "u" + datatype }
                let array = ASDFYAML.ndarray(source: blocks.count, datatype: datatype, shape: hdu.axes.reversed())
                fitsYAML += "  data: " + array + "\n"
                if mainArray == nil, hdu.axes.count >= 2, hdu.bscale == 1, hdu.bzero == 0 || flip > 0 { mainArray = array }
                blocks.append((hdu.dataOffset..<(hdu.dataOffset + hdu.dataBytes), flip))
            } else {
                fitsYAML += "  data: null\n"
            }
        }
        if let mainArray { yaml += "data: " + mainArray + "\n" }
        yaml += fitsYAML
        yaml += ASDFYAML.ifitsEntry(drawingSource: drawing == nil ? nil : blocks.count,
                                    drawingSize: drawing?.count ?? 0, regionLines: regions)
        yaml += "...\n"

        // The tree, then each array's bytes as they are in the FITS file, then the drawing.
        guard FileManager.default.createFile(atPath: url.path, contents: Data(yaml.utf8)) else {
            throw ASDFError("Couldn't create \(url.lastPathComponent).")
        }
        let handle = try FileHandle(forWritingTo: url)
        defer { try? handle.close() }
        try handle.seekToEnd()
        for (range, flip) in blocks {
            try handle.write(contentsOf: ASDFYAML.blockHeader(size: range.count))
            var start = range.lowerBound
            while start < range.upperBound {
                let end = min(start + (8 << 20), range.upperBound)      // 8 MB at a time (a whole number of values)
                if flip > 0 {
                    var chunk = [UInt8](fits[start..<end])
                    for i in stride(from: 0, to: chunk.count, by: flip) { chunk[i] ^= 0x80 }   // big-endian: first byte
                    try handle.write(contentsOf: chunk)
                } else {
                    try handle.write(contentsOf: fits[start..<end])
                }
                start = end
            }
        }
        if let drawing {
            try handle.write(contentsOf: ASDFYAML.blockHeader(size: drawing.count) + drawing)
        }
    }

    /// The FITS file as ASDF bytes (for files built in memory, like the SNR result).
    static func data(fromFITS fits: Data) throws -> Data {
        let url = FileManager.default.temporaryDirectory.appendingPathComponent("ASDF-out-\(UUID().uuidString).asdf")
        defer { try? FileManager.default.removeItem(at: url) }
        try write(fits: fits, to: url)
        return try Data(contentsOf: url)
    }

    /// The ndarray datatype of an image HDU's data, or nil if it has no array iFITS can write.
    private static func datatype(_ hdu: FITSHDUInfo) -> String? {
        guard hdu.index == 0 || hdu.xtension == "IMAGE", hdu.keys["ZIMAGE"] == nil else { return nil }
        let axes = hdu.axes
        guard !axes.isEmpty, axes.allSatisfy({ $0 > 0 }),
              let bytes = FITSHDUList.product(axes + [abs(hdu.bitpix) / 8]), bytes == hdu.dataBytes else { return nil }
        switch hdu.bitpix {
        case 8: return "uint8"
        case 16: return "int16"
        case 32: return "int32"
        case 64: return "int64"
        case -32: return "float32"
        case -64: return "float64"
        default: return nil
        }
    }

    /// A header card as [keyword, value, comment] (COMMENT and HISTORY: [keyword, text]).
    private static func cardYAML(_ card: FITSHeaderCard) -> String {
        let key = ASDFYAML.quoted(card.keyword)
        guard card.isValue else { return "[\(key), \(ASDFYAML.quoted(card.comment))]" }
        let raw = card.value
        let value: String
        if card.isString {
            value = ASDFYAML.quoted(raw)
        } else if raw == "T" || raw == "F" {
            value = raw == "T" ? "true" : "false"
        } else if let i = Int(raw) {
            value = String(i)
        } else if let d = Double(raw.replacingOccurrences(of: "D", with: "E")) {
            value = ASDFYAML.number(d)
        } else if raw.isEmpty {
            value = "null"
        } else {
            value = ASDFYAML.quoted(raw)
        }
        return card.comment.isEmpty ? "[\(key), \(value)]" : "[\(key), \(value), \(ASDFYAML.quoted(card.comment))]"
    }
}
