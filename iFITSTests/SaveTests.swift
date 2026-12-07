//
//  SaveTests.swift
//  iFITS
//
//  Created by Derod Deal on 12/7/26.
//

import Testing
import Foundation
@testable import iFITS

@MainActor
struct SaveTests {
    @Test func saveRegion() throws {
        let folder = URL(filePath: #filePath).deletingLastPathComponent()
        let before = try Data(contentsOf: folder.appending(path: "test.fits"))
        
        let region = FITSRegion(shape: .ellipse, name: "Test", center: CGPoint(x: 20, y: 20), size: CGSize(width: 10, height: 6), angle: 30, colorHex: "#00FF00")
        
        let after = FITSAnnotationStore.updating(before, drawing: nil, regionLines: DS9Regions.fitsLines([region]))
        
        try after.write(to: folder.appending(path: "test_after.fits"))
        
    }
}
