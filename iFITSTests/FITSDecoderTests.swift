//
//  FITSDecoderTests.swift
//  iFITS
//
//  Created by Derod Deal on 12/12/26.
//

import Testing
import Foundation
@testable import iFITS

@MainActor
struct FITSDecoderTests {
    @Test func ReadBytesFromDecoder() throws{
        let file = URL(filePath: #filePath)
            .deletingLastPathComponent()
            .appending(path: "test.fits")
        
        let fileBytes = try Data(contentsOf: file)
        print("Number of bytes: ", fileBytes.count)

        #expect(fileBytes.count == 2347200)
        
    }
}
