//
//  ASDFTests.swift
//  iFITS
//
//  Reading ASDF files as FITS, FITS ↔ ASDF conversion, and saving annotations into ASDF files.
//

import Testing
import Foundation
@testable import iFITS

@MainActor
struct ASDFTests {
    /// A small ASDF file like the asdf Python library writes: a little-endian float32 cube, a
    /// uint16 image, a strided view, a big-endian quantity with a unit, a masked image, an inline
    /// array and FITS-style WCS keywords.
    static func sampleASDF() -> Data {
        func bytes<T>(_ values: [T]) -> Data { values.withUnsafeBufferPointer { Data(buffer: $0) } }
        let cube = bytes((0..<60).map { Float($0) })                          // little-endian on Apple chips
        let dq = bytes((0..<20).map { UInt16(60000 + $0) })
        let base = bytes((0..<48).map { Int32($0) })                           // 8 × 6
        let flux = bytes((0..<6).map { (Double($0) * 1.5).bitPattern.bigEndian })
        let masked = bytes([Float(1), -1, 3, 4])
        let tree = """
            meta:
              telescope: TEST
              wcsinfo: {ctype1: RA---TAN, ctype2: DEC--TAN, crval1: 150.0, crval2: 2.0, crpix1: 3.0, crpix2: 2.0,
                cdelt1: -0.0001, cdelt2: 0.0001}
              filters: [F150W, F200W]
            data: !core/ndarray-1.1.0
              source: 0
              datatype: float32
              byteorder: little
              shape: [3, 4, 5]
            dq: !core/ndarray-1.1.0 {source: 1, datatype: uint16, byteorder: little, shape: [4, 5]}
            strided: !core/ndarray-1.1.0 {source: 2, datatype: int32, byteorder: little, shape: [4, 2], strides: [48, 12]}
            flux: !unit/quantity-1.3.0
              unit: !unit/unit-1.0.0 MJy.sr**-1
              value: !core/ndarray-1.1.0 {source: 3, datatype: float64, byteorder: big, shape: [2, 3]}
            masked: !core/ndarray-1.1.0 {source: 4, datatype: float32, byteorder: little, shape: [2, 2], mask: -1.0}
            small: !core/ndarray-1.1.0
              data:
              - [1.0, 2.0]
              - [3.0, 4.0]

            """
        var file = Data((ASDFYAML.fileStart + tree + "...\n").utf8)
        for block in [cube, dq, base, flux, masked] {
            file += ASDFYAML.blockHeader(size: block.count) + block
        }
        return file
    }

    static func temporaryFile(_ name: String) -> URL {
        let folder = FileManager.default.temporaryDirectory.appending(path: "ASDFTests-\(UUID().uuidString)")
        try? FileManager.default.createDirectory(at: folder, withIntermediateDirectories: true)
        return folder.appending(path: name)
    }

    static func readers(_ fits: Data) -> [String: FITSImageReader] {
        var out: [String: FITSImageReader] = [:]
        for hdu in FITSHDUList.scan(fits) {
            if let r = FITSImageReader(data: fits, hdu: hdu) { out[hdu.name] = r }
        }
        return out
    }

    @Test func readsASDFArraysAsFITS() throws {
        let url = Self.temporaryFile("sample.asdf")
        try Self.sampleASDF().write(to: url)
        let fits = try ASDFToFITS.fitsData(contentsOf: url)
        let images = Self.readers(fits)

        let cube = try #require(images["data"])
        #expect(cube.axes == [5, 4, 3])
        #expect(cube.value(x: 3, y: 2, plane: 2) == Float(2 * 20 + 2 * 5 + 3))
        #expect(images["dq"]?.value(x: 4, y: 3) == 60019)
        #expect(images["strided"]?.axes == [2, 4])
        #expect(images["strided"]?.value(x: 1, y: 1) == 15)          // base[2][3]
        #expect(images["flux"]?.value(x: 2, y: 1) == 7.5)
        #expect(images["flux"]?.unit == "MJy.sr**-1")
        #expect(images["masked"]?.value(x: 1, y: 0)?.isNaN == true)
        #expect(images["small"]?.value(x: 0, y: 1) == 3)

        let header = try FITSDecoder.loadFITS(with: fits, hdu: 0).headerDict
        #expect(header["CTYPE1"] == "RA---TAN")
        #expect(FITSHDUList.number(header["CRVAL1"]) == 150)
        #expect(header["EXTNAME"] == "data")
    }

    /// A FITS file with an empty primary HDU, a float32 cube with WCS, and a uint16 image
    /// (int16 with BZERO = 32768).
    static func sampleFITS() -> Data {
        typealias W = FITSImageWriter
        var file = W.headerData([W.bool("SIMPLE", true), W.int("BITPIX", 8), W.int("NAXIS", 0),
                                 W.bool("EXTEND", true), W.string("OBJECT", "M51", "Target"),
                                 W.real("EXPTIME", 12.5, "s")] + W.text("COMMENT", "Made for ASDF tests."))
        file += W.headerData([W.string("XTENSION", "IMAGE"), W.int("BITPIX", -32), W.int("NAXIS", 3),
                              W.int("NAXIS1", 4), W.int("NAXIS2", 3), W.int("NAXIS3", 2),
                              W.int("PCOUNT", 0), W.int("GCOUNT", 1), W.string("EXTNAME", "SCI"),
                              W.string("CTYPE1", "RA---TAN"), W.string("CTYPE2", "DEC--TAN"),
                              W.real("CRVAL1", 202.47), W.real("CRVAL2", 47.19), W.real("CDELT1", -2.5e-5),
                              W.string("BUNIT", "MJy/sr"), W.bool("FLAG", false, "A logical")])
        var cube = Data(count: 24 * 4)
        W.write((0..<24).map { Float($0) * 0.5 }, into: &cube, at: 0)
        file += cube + W.dataPadding(for: cube.count)
        file += W.headerData([W.string("XTENSION", "IMAGE"), W.int("BITPIX", 16), W.int("NAXIS", 2),
                              W.int("NAXIS1", 4), W.int("NAXIS2", 3), W.int("PCOUNT", 0), W.int("GCOUNT", 1),
                              W.real("BZERO", 32768), W.real("BSCALE", 1), W.string("EXTNAME", "DQ")])
        var dq = Data()
        for v in 0..<12 { withUnsafeBytes(of: Int16(truncatingIfNeeded: 65000 + v - 32768).bigEndian) { dq.append(contentsOf: $0) } }
        file += dq + W.dataPadding(for: dq.count)
        return file
    }

    @Test func fitsToASDFAndBack() throws {
        let original = Self.sampleFITS()
        let asdfURL = Self.temporaryFile("test.asdf")
        try FITSToASDF.write(fits: original, to: asdfURL)
        let back = try ASDFToFITS.fitsData(contentsOf: asdfURL)

        let before = FITSHDUList.scan(original).filter(\.isImage)
        let after = FITSHDUList.scan(back).filter(\.isImage)
        #expect(before.count == 2 && after.count == 2)
        #expect(Self.readers(back)["DQ"]?.value(x: 3, y: 2) == 65011)
        for (a, b) in zip(before, after) {
            let ra = try #require(FITSImageReader(data: original, hdu: a))
            let rb = try #require(FITSImageReader(data: back, hdu: b))
            #expect(ra.axes == rb.axes)
            #expect(ra.plane(0)?.map(\.bitPattern) == rb.plane(0)?.map(\.bitPattern))
            // Every header value survives (layout keywords are rewritten).
            for (key, value) in a.keys where !FITSImageWriter.layoutKeywords.contains(key) && !key.hasPrefix("NAXIS") {
                #expect(FITSHDUList.number(b.keys[key]) == FITSHDUList.number(value) || b.keys[key] == value, "\(key)")
            }
        }
    }

    @Test func savesAnnotationsIntoASDF() throws {
        let url = Self.temporaryFile("annotated.asdf")
        try Self.sampleASDF().write(to: url)
        let drawing = Data((0..<5000).map { UInt8($0 % 251) })
        let regions = ["# Region file format: DS9", "image", "circle(3,2,1.5) # text={it's here}"]

        // First save: the tree grows past the blocks, so the file is written again.
        #expect(try ASDFAnnotationStore.saveInPlace(at: url, drawing: drawing, regionLines: regions))
        // The same again: nothing to do.
        #expect(try ASDFAnnotationStore.saveInPlace(at: url, drawing: drawing, regionLines: regions) == false)
        var fits = try ASDFToFITS.fitsData(contentsOf: url)
        #expect(FITSAnnotationStore.readDrawingData(from: fits) == drawing)
        #expect(FITSAnnotationStore.readRegionText(from: fits) == regions.joined(separator: "\n"))

        // Second save fits in the padding: only the tree and the drawing block change.
        func size() throws -> Int { try FileManager.default.attributesOfItem(atPath: url.path)[.size] as? Int ?? 0 }
        let sizeBefore = try size()
        let newDrawing = Data(repeating: 7, count: 100)
        #expect(try ASDFAnnotationStore.saveInPlace(at: url, drawing: newDrawing, regionLines: regions + ["box(1,1,2,2,0)"]))
        #expect(try size() == sizeBefore - drawing.count + newDrawing.count)
        fits = try ASDFToFITS.fitsData(contentsOf: url)
        #expect(FITSAnnotationStore.readDrawingData(from: fits) == newDrawing)
        #expect(FITSAnnotationStore.readRegionText(from: fits)?.hasSuffix("box(1,1,2,2,0)") == true)

        // The arrays are untouched.
        #expect(Self.readers(fits)["data"]?.value(x: 3, y: 2, plane: 2) == Float(2 * 20 + 2 * 5 + 3))

        // Removing everything removes the ifits entry and the drawing block.
        #expect(try ASDFAnnotationStore.saveInPlace(at: url, drawing: nil, regionLines: []))
        let file = try ASDFFile(data: Data(contentsOf: url))
        #expect(file.tree[ASDFYAML.ifitsKey] == nil)
        #expect(file.blocks.count == 5)
    }

    /// Written by the asdf Python library (6.0, ASDF Standard 1.6): a little-endian float32
    /// quantity cube in DN/s, a uint16 image and a strided view, nested under "roman".
    static let pythonASDF = Data(base64Encoded: [
            "I0FTREYgMS4wLjAKI0FTREZfU1RBTkRBUkQgMS42LjAKJVlBTUwgMS4xCiVUQUcgISB0YWc6c3RzY2kuZWR1OmFzZGYvCi0tLSAh",
            "Y29yZS9hc2RmLTEuMS4wCmFzZGZfbGlicmFyeTogIWNvcmUvc29mdHdhcmUtMS4wLjAge2F1dGhvcjogVGhlIEFTREYgRGV2ZWxv",
            "cGVycywgaG9tZXBhZ2U6ICdodHRwOi8vZ2l0aHViLmNvbS9hc2RmLWZvcm1hdC9hc2RmJywKICBuYW1lOiBhc2RmLCB2ZXJzaW9u",
            "OiA2LjAuMH0KaGlzdG9yeToKICBleHRlbnNpb25zOgogIC0gIWNvcmUvZXh0ZW5zaW9uX21ldGFkYXRhLTEuMC4wCiAgICBleHRl",
            "bnNpb25fY2xhc3M6IGFzZGYuZXh0ZW5zaW9uLl9tYW5pZmVzdC5NYW5pZmVzdEV4dGVuc2lvbgogICAgZXh0ZW5zaW9uX3VyaTog",
            "YXNkZjovL2FzZGYtZm9ybWF0Lm9yZy9jb3JlL2V4dGVuc2lvbnMvY29yZS0xLjYuMAogICAgbWFuaWZlc3Rfc29mdHdhcmU6ICFj",
            "b3JlL3NvZnR3YXJlLTEuMC4wIHtuYW1lOiBhc2RmX3N0YW5kYXJkLCB2ZXJzaW9uOiAxLjUuMH0KICAgIHNvZnR3YXJlOiAhY29y",
            "ZS9zb2Z0d2FyZS0xLjAuMCB7bmFtZTogYXNkZiwgdmVyc2lvbjogNi4wLjB9CiAgLSAhY29yZS9leHRlbnNpb25fbWV0YWRhdGEt",
            "MS4wLjAKICAgIGV4dGVuc2lvbl9jbGFzczogYXNkZi5leHRlbnNpb24uX21hbmlmZXN0Lk1hbmlmZXN0RXh0ZW5zaW9uCiAgICBl",
            "eHRlbnNpb25fdXJpOiBhc2RmOi8vYXN0cm9weS5vcmcvYXN0cm9weS9leHRlbnNpb25zL3VuaXRzLTEuMy4wCiAgICBzb2Z0d2Fy",
            "ZTogIWNvcmUvc29mdHdhcmUtMS4wLjAge25hbWU6IGFzZGYtYXN0cm9weSwgdmVyc2lvbjogMC4xMi4wfQogIC0gIWNvcmUvZXh0",
            "ZW5zaW9uX21ldGFkYXRhLTEuMC4wCiAgICBleHRlbnNpb25fY2xhc3M6IGFzZGYuZXh0ZW5zaW9uLl9tYW5pZmVzdC5NYW5pZmVz",
            "dEV4dGVuc2lvbgogICAgZXh0ZW5zaW9uX3VyaTogYXNkZjovL2FzZGYtZm9ybWF0Lm9yZy9hc3Ryb25vbXkvZXh0ZW5zaW9ucy9h",
            "c3Ryb25vbXktMS4yLjAKICAgIG1hbmlmZXN0X3NvZnR3YXJlOiAhY29yZS9zb2Z0d2FyZS0xLjAuMCB7bmFtZTogYXNkZl9zdGFu",
            "ZGFyZCwgdmVyc2lvbjogMS41LjB9CiAgICBzb2Z0d2FyZTogIWNvcmUvc29mdHdhcmUtMS4wLjAge25hbWU6IGFzZGYtYXN0cm9w",
            "eSwgdmVyc2lvbjogMC4xMi4wfQpyb21hbjoKICBkYXRhOiAhdW5pdC9xdWFudGl0eS0xLjMuMAogICAgdW5pdDogITx0YWc6YXN0",
            "cm9weS5vcmc6YXN0cm9weS91bml0cy91bml0LTEuMC4wPiBETiAvIHMKICAgIHZhbHVlOiAhY29yZS9uZGFycmF5LTEuMS4wCiAg",
            "ICAgIHNvdXJjZTogMAogICAgICBkYXRhdHlwZTogZmxvYXQzMgogICAgICBieXRlb3JkZXI6IGxpdHRsZQogICAgICBzaGFwZTog",
            "WzIsIDMsIDRdCiAgZHE6ICFjb3JlL25kYXJyYXktMS4xLjAKICAgIHNvdXJjZTogMQogICAgZGF0YXR5cGU6IHVpbnQxNgogICAg",
            "Ynl0ZW9yZGVyOiBsaXR0bGUKICAgIHNoYXBlOiBbMywgNF0KICBtZXRhOgogICAgd2NzaW5mbzoge2NydmFsMTogMTAuNSwgY3R5",
            "cGUxOiBSQS0tLVRBTn0KICB2aWV3OiAhY29yZS9uZGFycmF5LTEuMS4wCiAgICBzb3VyY2U6IDIKICAgIGRhdGF0eXBlOiBpbnQz",
            "MgogICAgYnl0ZW9yZGVyOiBsaXR0bGUKICAgIHNoYXBlOiBbMywgM10KLi4uCtNCTEsAMAAAAAAAAAAAAAAAAAAAAGAAAAAAAAAA",
            "YAAAAAAAAABgjO3uf7XB+BWxDxbBTfjezAAAAAAAAIA/AAAAQAAAQEAAAIBAAACgQAAAwEAAAOBAAAAAQQAAEEEAACBBAAAwQQAA",
            "QEEAAFBBAABgQQAAcEEAAIBBAACIQQAAkEEAAJhBAACgQQAAqEEAALBBAAC4QdNCTEsAMAAAAAAAAAAAAAAAAAAAABgAAAAAAAAA",
            "GAAAAAAAAAAYydCfeeQYx1IZMjiUGOxyxuj96f3q/ev97P3t/e797/3w/fH98v3z/dNCTEsAMAAAAAAAAAAAAAAAAAAAACQAAAAA",
            "AAAAJAAAAAAAAAAkVz8p2Vtsb0weBNjypYCSkgEAAAAEAAAABwAAABEAAAAUAAAAFwAAACEAAAAkAAAAJwAAACNBU0RGIEJMT0NL",
            "IElOREVYCiVZQU1MIDEuMQotLS0KLSAxNjIxCi0gMTc3MQotIDE4NDkKLi4uCg=="
        ].joined())!

    @Test func readsFileWrittenByAsdfPython() throws {
        let url = Self.temporaryFile("tiny.asdf")
        try Self.pythonASDF.write(to: url)
        let fits = try ASDFToFITS.fitsData(contentsOf: url)
        let images = Self.readers(fits)
        let cube = try #require(images["roman/data"])
        #expect(cube.axes == [4, 3, 2])
        #expect(cube.value(x: 2, y: 1, plane: 1) == 18)
        #expect(cube.unit == "DN / s" || cube.unit == "DN.s**-1")
        #expect(images["roman/dq"]?.value(x: 3, y: 2) == 65011)
        #expect(images["roman/view"]?.value(x: 1, y: 1) == 20)     // base[2][4]
        #expect(try FITSDecoder.loadFITS(with: fits, hdu: 0).headerDict["CTYPE1"] == "RA---TAN")
    }
}
