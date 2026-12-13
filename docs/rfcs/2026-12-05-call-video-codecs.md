# Hardware video codecs in calls

## Problem

Calls encrypt media frames end-to-end with the key agreed in `x.call.inv` and `x.call.offer`, in addition to DTLS-SRTP. The frame encryption leaves only VP8's payload header in clear (10 bytes of key frames, 3 bytes of delta frames), as WebRTC's packetizer and depacketizer need it. So all calls send VP8, and the apps restrict video to VP8:

- Android and desktop (call.js): VP8 is put first in the codec preferences of video transceivers;
- iOS: the codec factories create only VP8 encoders and decoders. With the default factories, two apps chose H.264, and no video arrived.

Phones encode and decode VP8 in software, while H.264 is encoded and decoded by the hardware of nearly all phones (MediaCodec on Android, VideoToolbox on iOS). Software encoding of video uses more battery, heats the phone, and lowers the resolution and frame rate that the phone can send.

## Design

1. Clients announce the video codecs whose frames they can encrypt and decrypt, in the order of their preference.
2. A frame format for H.264 that WebRTC can packetize after encryption.
3. Both clients choose the codec by the same rule, so that the call uses H.264 only when both clients support its frame format.

### Protocol

`CallCapabilities` in `callType` of `x.call.inv` and `x.call.offer` has an optional property `videoCodecs`:

```json
"capabilities": {"encryption": true, "videoCodecs": ["h264", "vp8"]}
```

- The list contains the codecs whose frames the client encrypts and decrypts, in the order of preference. A client lists a codec first when it encodes it in hardware.
- A missing list means `["vp8"]`: the clients of earlier versions.
- Unknown codec names are ignored, so that later versions can add codecs (e.g. AV1) without a protocol change.

The chat core passes the property between the apps and the messages without interpreting it. The apps pass the peer's capabilities to the WebRTC code in the commands `start` (from the call invitation) and `offer` (from the offer).

### Choice of the codec

The callee makes the WebRTC offer, the caller makes the answer. Both know both lists when they set codec preferences, and both make the same choice:

- H.264 is put first when both lists contain `"h264"` and one of them has it first, i.e. at least one device encodes H.264 in hardware;
- otherwise VP8 is put first, as before.

Both codecs stay negotiated in SDP. A client of an earlier version keeps VP8 first in its offer or answer, and the answer keeps the codec order of the offer, so calls with earlier versions use VP8.

A device that listed H.264 first, but whose WebRTC encodes H.264 in software (the hardware encoder is busy or failed, reported by `powerEfficientEncoder` in the sender's statistics), switches its sender to VP8 (`RTCRtpEncodingParameters.codec`); the peer decodes the frames of both negotiated codecs.

### Frame format of H.264

H.264 frames are in Annex B format: NAL units after start codes (`00 00 01`, or `00 00 00 01`). WebRTC packetizes the frame by NAL units (RFC 6184), and the receiver parses the NAL unit headers and the beginning of slice headers (`first_mb_in_slice`, `slice_type`, `pic_parameter_set_id`) before the frame is decrypted.

Encryption of a frame:

1. Find the NAL units as WebRTC finds them: by the start codes, a zero byte before a 3-byte start code belonging to the start code.
2. In NAL units of types 1-5 (coded slices), the bytes after the NAL header and 8 more bytes are the encrypted parts. NAL units of other types (SPS, PPS, SEI, AUD) and the clear bytes of slices stay in clear.
3. The encrypted parts, in their order, are encrypted with AES-256-GCM, with the call key and a random 12-byte IV. The ciphertext replaces the parts, and the 16-byte tag and the IV are appended to the frame. The frame grows by 28 bytes, as VP8 frames do.
4. If the encrypted frame has other NAL units than the original frame (the ciphertext, tag or IV contain a start code, or a zero byte before one), the frame is encrypted again with another IV, up to 8 times; then the frame is not sent. A start code appears in fewer than 1 in 100 encrypted frames of 100 KB.

Decryption finds the NAL units in the frame without the last 28 bytes, and decrypts the same parts. The receiver's frame may have other start codes (4 bytes instead of 3) and additional SPS and PPS, which do not change the parts. A frame that fails to decrypt is dropped, and the decoder requests a key frame.

A frame is recognized as H.264 by its first bytes, a start code followed by a valid NAL header. A VP8 frame never starts with them: its first byte is odd in delta frames, and key frames have `9d 01 2a` in bytes 3-5. So each frame is encrypted and decrypted by the format of its codec, also when the codec changes during the call.

## Security

What stays in clear:

- VP8 (unchanged): the first 10 bytes of key frames, with the resolution, and 3 bytes of delta frames.
- H.264: SPS and PPS (resolution, profile, encoder parameters), NAL headers, and the first 8 bytes of each slice header (slice type, frame number and picture order count). These are the same kinds of information as in VP8 payload headers, and they are also visible from packet sizes and timing. The image data is encrypted.

DTLS-SRTP still encrypts all media between the devices. The frame encryption protects the media against a compromised WebRTC transport, as before. The DTLS fingerprints and the DH keys of the frame key are sent in the same end-to-end encrypted messages.

The codec list is sent inside end-to-end encrypted messages, so servers do not see it. A contact learns whether the other device encodes H.264 in hardware; the contact also learns it from the received video.

A malicious contact can send malformed frames to the decoder, as with VP8 now. Hardware H.264 decoders are a different attack surface than libvpx; the decoder is the same that the platform uses for H.264 video in other apps and in the browser.

## Compatibility

| One client | The other client | Video |
|---|---|---|
| earlier version | any version | VP8 |
| Android or desktop without hardware H.264 | Android or desktop without hardware H.264 | VP8 |
| Android with hardware H.264, or iOS | current version | H.264 |

Desktop apps list H.264 only in Chromium-based browsers, where the frame format was tested; in other browsers they list VP8 only.

## Testing

- packages/simplex-chat-webrtc/test/codecs.test.js: calls with H.264 and VP8 between two Chromium peers, with encryption on the main thread (Android) and in a worker (desktop), with another key (no frame decoded), with a peer that does not list codecs (VP8), the switch to VP8 when H.264 is encoded in software, and the frame format with start codes in plaintext and ciphertext.
- A call between the current call.js and the call.js of the previous version uses VP8 in both directions.
- apps/ios/SimpleX Unit Tests/H264FrameTests.swift: the frame format of the iOS app. Frames encrypted by call.js were decrypted by the Swift code and vice versa, with AES-GCM of swift-crypto on Linux.
