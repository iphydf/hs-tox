// Everything about pushes that doesn't need iOS. ios/PushTest runs this code on a
// Mac.

import CryptoKit
import Foundation

/// Decrypt a Web Push message as in RFC 8291. The key contains our private P-256
/// key and the auth secret. Returns nil if the message is not for this key.
func decrypt(_ message: Data, key: Data) -> Data? {
    let message = [UInt8](message), key = [UInt8](key)
    // Salt, record size, key length and sender key.
    let header = 16 + 4 + 1 + 65, tag = 16
    guard key.count == 32 + 16, message.count > header + tag, message[20] == 65 else { return nil }
    let salt = Data(message[..<16]), sender = Data(message[21..<header])
    let end = message.count - tag
    do {
        let ours = try P256.KeyAgreement.PrivateKey(rawRepresentation: Data(key[..<32]))
        let theirs = try P256.KeyAgreement.PublicKey(x963Representation: sender)
        let secret = try ours.sharedSecretFromKeyAgreement(with: theirs)
        let input = secret.hkdfDerivedSymmetricKey(
            using: SHA256.self, salt: Data(key[32...]),
            sharedInfo: Data("WebPush: info\0".utf8) + ours.publicKey.x963Representation + sender,
            outputByteCount: 32)
        func derive(_ name: String, _ size: Int) -> SymmetricKey {
            HKDF<SHA256>.deriveKey(
                inputKeyMaterial: input, salt: salt, info: Data("Content-Encoding: \(name)\0".utf8), outputByteCount: size)
        }
        let nonce = try AES.GCM.Nonce(data: derive("nonce", 12).withUnsafeBytes { Data($0) })
        let box = try AES.GCM.SealedBox(
            nonce: nonce, ciphertext: Data(message[header..<end]), tag: Data(message[end...]))
        let record = [UInt8](try AES.GCM.open(box, using: derive("aes128gcm", 16)))
        // The text ends with a 2 and then any number of zeros.
        guard let last = record.lastIndex(where: { $0 != 0 }), record[last] == 2 else { return nil }
        return Data(record[..<last])
    } catch {
        return nil
    }
}

/// A msgpack value. We need to read all types, because homes may add new fields.
enum Value {
    case int(Int64), bool(Bool), text(String), bytes(Data), array([Value]), other
}

struct Reader {
    struct Invalid: Error {}

    private var rest: ArraySlice<UInt8>

    init(_ data: Data) {
        rest = [UInt8](data)[...]
    }

    private mutating func take(_ count: Int) throws -> ArraySlice<UInt8> {
        guard count <= rest.count else { throw Invalid() }
        defer { rest = rest.dropFirst(count) }
        return rest.prefix(count)
    }

    /// Read a big-endian number with 1, 2, 4 or 8 bytes.
    private mutating func number(_ size: Int) throws -> UInt64 {
        try take(size).reduce(0) { $0 << 8 | UInt64($1) }
    }

    private mutating func values(_ count: Int, _ depth: Int) throws -> [Value] {
        guard depth < 8, count <= rest.count else { throw Invalid() }
        return try (0..<count).map { _ in try value(depth + 1) }
    }

    mutating func value(_ depth: Int = 0) throws -> Value {
        let type = UInt8(try number(1))
        // Most types come in different sizes.
        func size(_ first: UInt8) -> Int { 1 << Int(type - first) }
        func string(_ count: Int) throws -> Value { .text(String(decoding: try take(count), as: UTF8.self)) }
        func map(_ count: Int) throws -> Value {
            guard count <= rest.count else { throw Invalid() }
            _ = try values(2 * count, depth)
            return .other
        }
        switch type {
        case 0x00...0x7f: return .int(Int64(type))
        case 0x80...0x8f: return try map(Int(type & 0x0f))
        case 0x90...0x9f: return .array(try values(Int(type & 0x0f), depth))
        case 0xa0...0xbf: return try string(Int(type & 0x1f))
        case 0xc2, 0xc3: return .bool(type == 0xc3)
        case 0xc4...0xc6: return .bytes(Data(try take(Int(try number(size(0xc4))))))
        case 0xc7...0xc9:
            _ = try take(1 + Int(try number(size(0xc7))))
            return .other
        case 0xca, 0xcb:
            _ = try take(4 * size(0xca))
            return .other
        case 0xcc...0xcf: return .int(Int64(clamping: try number(size(0xcc))))
        case 0xd0...0xd3:
            let shift = 64 - 8 * size(0xd0)
            return .int(Int64(bitPattern: try number(size(0xd0)) << UInt64(shift)) >> Int64(shift))
        case 0xd4...0xd8:
            _ = try take(1 + size(0xd4))
            return .other
        case 0xd9...0xdb: return try string(Int(try number(size(0xd9))))
        case 0xdc, 0xdd: return .array(try values(Int(try number(2 * size(0xdc))), depth))
        case 0xde, 0xdf: return try map(Int(try number(2 * size(0xde))))
        case 0xe0...0xff: return .int(Int64(Int8(bitPattern: type)))
        default: return .other
        }
    }
}

/// The messages in a push. See `Preview` in account-sync.md.
struct Preview {
    struct Line {
        let kind: Int64
        let sender: String
        let text: String
        let time: Date
        let video: Bool

        init?(_ value: Value) {
            guard case .array(let fields) = value, fields.count >= 5,
                case .int(let kind) = fields[0],
                case .text(let sender) = fields[1],
                case .text(let text) = fields[2],
                case .int(let time) = fields[3],
                case .bool(let video) = fields[4]
            else { return nil }
            self.kind = kind
            self.sender = sender
            self.text = text
            self.time = Date(timeIntervalSince1970: Double(time) / 1000)
            self.video = video
        }
    }

    /// We need the IDs in hex, because hTox uses that in the names of values.
    let account: String
    let graph: String
    let event: String
    let chat: String
    let lines: [Line]
    let unread: Int

    init?(_ data: Data) {
        var reader = Reader(data)
        guard case .array(let fields)? = try? reader.value(), fields.count >= 6,
            case .bytes(let account) = fields[0],
            case .bytes(let graph) = fields[1],
            case .bytes(let event) = fields[2],
            case .text(let chat) = fields[3],
            case .array(let lines) = fields[4],
            case .int(let unread) = fields[5]
        else { return nil }
        self.account = hex(account)
        self.graph = hex(graph)
        self.event = hex(event)
        self.chat = chat
        self.lines = lines.compactMap(Line.init)
        self.unread = Int(clamping: unread)
    }
}

func hex(_ data: Data) -> String {
    data.map { String(format: "%02x", $0) }.joined()
}

/// The text of a notification. Lines show their time if they're more than a few
/// minutes old.
struct Texts {
    /// Nickname of the friend on this phone.
    var nickname: String?
    /// The name of the profile. Empty if there is only one.
    var profile = ""
    var now = Date()
    var calendar = Calendar.current

    func title(_ preview: Preview) -> String {
        let name = preview.lines.first?.kind == 67 ? "Friend request" : nickname ?? preview.chat
        // iOS just shows the text if there is no name.
        return profile.isEmpty || name.isEmpty ? name : "\(name) (\(profile))"
    }

    /// The newest line comes first. iOS doesn't show more than a few of them.
    func body(_ preview: Preview) -> String {
        preview.lines.reversed().map { late($0) + line($0) }.joined(separator: "\n")
    }

    private func line(_ line: Preview.Line) -> String {
        switch line.kind {
        case 5: return said(line, "\u{1F4CE} \(line.text)")
        case 8: return line.video ? "Video call" : "Voice call"
        case 9: return line.video ? "Missed video call" : "Missed voice call"
        case 10: return line.sender.isEmpty ? "\(line.text) (privately)" : "\(line.sender) (privately): \(line.text)"
        case 72: return "Invited you to \(line.text)"
        default: return said(line, line.text)
        }
    }

    private func said(_ line: Preview.Line, _ text: String) -> String {
        line.sender.isEmpty ? text : "\(line.sender): \(text)"
    }

    private func late(_ line: Preview.Line) -> String {
        guard now.timeIntervalSince(line.time) > 5 * 60 else { return "" }
        let format = DateFormatter()
        format.calendar = calendar
        format.locale = calendar.locale ?? .current
        format.timeZone = calendar.timeZone
        format.timeStyle = .short
        format.dateStyle = calendar.isDate(line.time, inSameDayAs: now) ? .none : .short
        return "[\(format.string(from: line.time))] "
    }
}
