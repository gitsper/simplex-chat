import XCTest
@testable import SimpleX

// The frame format of H.264 is the same as in call.js (packages/simplex-chat-webrtc/test/codecs.test.js);
// crypt functions here replace chat_encrypt_media and chat_decrypt_media, with the same layout: ciphertext, tag, IV.
final class H264FrameTests: XCTestCase {
    private let ivTagBytes = 28

    private func nalu(_ header: UInt8, _ length: Int, _ fill: (Int) -> UInt8) -> [UInt8] {
        [0, 0, 0, 1, header] + (0 ..< length).map(fill)
    }

    private var frames: [String: [UInt8]] {
        let sps: [UInt8] = nalu(0x67, 12) { UInt8($0 + 1) }
        let pps: [UInt8] = nalu(0x68, 4) { UInt8($0 + 1) }
        let idr: [UInt8] = nalu(0x65, 3000) { UInt8($0 * 7 % 256) }
        let zeros: [UInt8] = nalu(0x41, 2000) { [0, 0, 3, 0x80][$0 % 4] }
        let slice1: [UInt8] = nalu(0x41, 500) { UInt8($0 % 256) }
        let slice2: [UInt8] = nalu(0x41, 600) { _ in 0x55 }
        let slice3: [UInt8] = nalu(0x41, 5) { _ in 9 }
        let short1: [UInt8] = [0, 0, 1, 0x41] + (1 ... 100).map { UInt8($0) }
        let short2: [UInt8] = [0, 0, 1, 0x41] + [UInt8](repeating: 3, count: 10)
        return [
            "key frame": sps + pps + idr,
            "delta frame with escaped zeros": zeros,
            "two slices and a short slice": slice1 + slice2 + slice3,
            "3-byte start codes": short1 + short2,
        ]
    }

    // a stream cipher with a random IV and a checksum as the tag
    private func encrypt(_ buf: inout [UInt8]) -> Bool {
        let n = buf.count - ivTagBytes
        let iv = (0 ..< 12).map { _ in UInt8.random(in: 0 ... 255) }
        for i in 0 ..< n { buf[i] ^= keystream(iv, i) }
        let tag = checksum(buf[0 ..< n])
        buf.replaceSubrange(n..., with: tag + iv)
        return true
    }

    private func decrypt(_ buf: inout [UInt8]) -> Bool {
        let n = buf.count - ivTagBytes
        guard n >= 0, checksum(buf[0 ..< n]) == Array(buf[n ..< n + 16]) else { return false }
        let iv = Array(buf[(n + 16)...])
        for i in 0 ..< n { buf[i] ^= keystream(iv, i) }
        return true
    }

    private func keystream(_ iv: [UInt8], _ i: Int) -> UInt8 { UInt8(truncatingIfNeeded: (Int(iv[i % 12]) + 1) * (i + 7) * 31 + i / 3) }

    private func checksum(_ b: ArraySlice<UInt8>) -> [UInt8] {
        var h = [UInt8](repeating: 0x5a, count: 16)
        for (i, x) in b.enumerated() { h[i % 16] = h[i % 16] &* 31 &+ x }
        return h
    }

    private func startCodes(_ d: [UInt8]) -> Int {
        d.indices.dropLast(2).filter { d[$0] == 0 && d[$0 + 1] == 0 && d[$0 + 2] == 1 }.count
    }

    func testEncryptedFramesKeepNalUnits() throws {
        for (name, frame) in frames {
            XCTAssertTrue(H264Frame.isH264(frame), name)
            for _ in 0 ..< 100 {
                let encrypted = try XCTUnwrap(H264Frame.encrypt(frame, ivTagBytes: ivTagBytes, encrypt), name)
                XCTAssertEqual(encrypted.count, frame.count + ivTagBytes, name)
                XCTAssertEqual(startCodes(encrypted), startCodes(frame), "\(name): no start codes in encrypted bytes")
                XCTAssertEqual(Array(encrypted.prefix(12)), Array(frame.prefix(12)), "\(name): NAL header and slice header bytes in clear")
                XCTAssertEqual(H264Frame.decrypt(encrypted, ivTagBytes: ivTagBytes, decrypt), frame, name)
            }
        }
    }

    func testSlicesAreEncrypted() throws {
        let frame = try XCTUnwrap(frames["key frame"])
        let encrypted = try XCTUnwrap(H264Frame.encrypt(frame, ivTagBytes: ivTagBytes, encrypt))
        // SPS and PPS in clear, IDR slice after its header and 8 bytes encrypted
        let idr = 4 + 13 + 4 + 5 + 4
        XCTAssertEqual(Array(encrypted[0 ..< idr + 1 + 8]), Array(frame[0 ..< idr + 1 + 8]))
        XCTAssertNotEqual(Array(encrypted[(idr + 1 + 8) ..< frame.count]), Array(frame[(idr + 1 + 8)...]))
    }

    func testDamagedFrameIsNotDecrypted() throws {
        var encrypted = try XCTUnwrap(H264Frame.encrypt(XCTUnwrap(frames["key frame"]), ivTagBytes: ivTagBytes, encrypt))
        encrypted[encrypted.count - 40] ^= 1
        XCTAssertNil(H264Frame.decrypt(encrypted, ivTagBytes: ivTagBytes, decrypt))
    }

    func testVP8FramesAreNotH264() {
        // key frame: start code 9d 01 2a in bytes 3-5, here with the partition size of 2048 bytes; delta frame: odd first byte
        XCTAssertFalse(H264Frame.isH264([0x00, 0x00, 0x01, 0x9d, 0x01, 0x2a, 0x80, 0x02]))
        XCTAssertFalse(H264Frame.isH264([0x31, 0x00, 0x00, 0x01, 0x41]))
        XCTAssertTrue(H264Frame.isH264(Data([0, 0, 0, 1, 0x41, 0])))
    }
}
