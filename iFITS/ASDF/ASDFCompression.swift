//
//  ASDFCompression.swift
//  iFITS Start
//
//  Decompresses ASDF binary blocks (lz4 and zlib) with Apple's Compression framework.
//

import Foundation
import Compression

nonisolated enum ASDFCompression {
    /// Block compressions iFITS can read ("" = not compressed).
    static let supported: Set<String> = ["", "lz4", "zlib"]

    /// The decompressed bytes of a block. `size` is the block's data size (from its header).
    static func decompress(_ data: Data, codec: String, size: Int) throws -> Data {
        switch codec {
        case "lz4": return try lz4(data, size: size)
        case "zlib": return try zlib(data, size: size)
        default: throw ASDFError("ASDF arrays compressed with “\(codec)” can't be read yet (lz4 and zlib can).")
        }
    }

    /// asdf's lz4 blocks are a series of chunks. Each chunk is:
    ///   4 bytes   big-endian length of the rest of the chunk
    ///   4 bytes   little-endian decompressed size of the chunk
    ///   …         one standard LZ4 block (what COMPRESSION_LZ4_RAW reads)
    private static func lz4(_ data: Data, size: Int) throws -> Data {
        var out = Data(count: size)
        var written = 0
        let ok = data.withUnsafeBytes { (src: UnsafeRawBufferPointer) -> Bool in
            out.withUnsafeMutableBytes { (dst: UnsafeMutableRawBufferPointer) -> Bool in
                guard let source = src.baseAddress, let destination = dst.baseAddress else { return size == 0 }
                var read = 0
                while read + 8 <= src.count {
                    let chunkLength = Int(UInt32(bigEndian: src.loadUnaligned(fromByteOffset: read, as: UInt32.self)))
                    let chunkSize = Int(UInt32(littleEndian: src.loadUnaligned(fromByteOffset: read + 4, as: UInt32.self)))
                    guard chunkLength >= 4, read + 4 + chunkLength <= src.count, written + chunkSize <= size else { return false }
                    let n = compression_decode_buffer(
                        (destination + written).assumingMemoryBound(to: UInt8.self), chunkSize,
                        (source + read + 8).assumingMemoryBound(to: UInt8.self), chunkLength - 4,
                        nil, COMPRESSION_LZ4_RAW)
                    guard n == chunkSize else { return false }
                    written += n
                    read += 4 + chunkLength
                }
                return true
            }
        }
        guard ok, written == size else { throw ASDFError("An lz4-compressed ASDF array is damaged.") }
        return out
    }

    /// zlib: one stream. COMPRESSION_ZLIB reads the raw deflate data after the 2-byte zlib header.
    private static func zlib(_ data: Data, size: Int) throws -> Data {
        var out = Data(count: size)
        let written = data.withUnsafeBytes { (src: UnsafeRawBufferPointer) -> Int in
            out.withUnsafeMutableBytes { (dst: UnsafeMutableRawBufferPointer) -> Int in
                guard src.count > 2, let source = src.baseAddress, let destination = dst.baseAddress else { return 0 }
                return compression_decode_buffer(
                    destination.assumingMemoryBound(to: UInt8.self), size,
                    (source + 2).assumingMemoryBound(to: UInt8.self), src.count - 2,
                    nil, COMPRESSION_ZLIB)
            }
        }
        guard written == size else { throw ASDFError("A zlib-compressed ASDF array is damaged.") }
        return out
    }
}
