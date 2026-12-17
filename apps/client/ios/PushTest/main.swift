// Tests for PushExtension/Preview.swift. ios/build.sh runs them on the Mac with the
// path of preview.json, which has the cases for homes.

import Foundation

var failures = 0

func check(_ name: String, _ got: String?, _ wanted: String?) {
    if got != wanted {
        failures += 1
        print("FAIL \(name): got \(got ?? "nothing"), wanted \(wanted ?? "nothing")")
    }
}

func data(_ hex: String) -> Data {
    let digits = Array(hex)
    return Data(stride(from: 0, to: digits.count, by: 2).map { UInt8(String(digits[$0...$0 + 1]), radix: 16)! })
}

func text(_ data: Data?) -> String? {
    data.map { String(decoding: $0, as: UTF8.self) }
}

// The example in RFC 8291, appendix A.
let key = data("ab5757a70dd4a53e553a6bbf71ffefea2874ec07a6b379e3c48f895a02dc33de" + "05305932a1c7eabe13b6cec9fda48882")
let header = "0c6bfaadad67958803092d454676f397" + "0000100041"
    + "04fe33f4ab0dea71914db55823f73b54948f41306d920732dbb9a59a53286482200e597a7b7bc260ba1c227998580992e93973002f3012a28ae8f06bbb78e5ec0f"
let example = data(header + "f297de5b429bba7153d3a4ae0caa091fd425f3b4b5414add8ab37a19c1bbb05cf5cb5b2a2e0562d558635641ec52812c6c8ff42e95ccb86be7cd")
check("the RFC's example", text(decrypt(example, key: key)), "When I grow up, I want to be a watermelon")
check("another key", text(decrypt(example, key: Data(key.reversed()))), nil)
check("a changed message", text(decrypt(example.dropLast() + [0], key: key)), nil)
check("a short message", text(decrypt(example.prefix(101), key: key)), nil)
check("an empty push", text(decrypt(data(header + "a7580f4914b55e437d844542c7f1811470"), key: key)), "")
let padded = data(header + "cd96b93562d29a1621bcd38e79da253f9d0584d5db356aa9e593187ce1da902b02f7bc8442dd62da9fc6a1538c2746f3")
check("a padded push", text(decrypt(padded, key: key)), "hi")

/// The IDs that all previews below start with.
let ids = ["aa", "11", "ee"].map { "c420" + String(repeating: $0, count: 32) }.joined()

var texts = Texts()
texts.now = Date(timeIntervalSince1970: 1_798_095_600)  // 2026-12-24 07:00 UTC
texts.calendar = Calendar(identifier: .gregorian)
texts.calendar.locale = Locale(identifier: "en_GB")
texts.calendar.timeZone = TimeZone(identifier: "UTC")!

func shows(_ name: String, _ fields: String, _ title: String, _ body: String, unread: Int = 1) {
    let bytes = data(String(fields.prefix(2)) + ids + fields.dropFirst(2))
    guard let preview = Preview(bytes) else { return check(name, nil, title) }
    check(name, texts.title(preview), title)
    check(name, texts.body(preview), body)
    check(name, String(preview.unread), String(unread))
    check(name, preview.account + preview.graph + preview.event, ids.replacingOccurrences(of: "c420", with: ""))
    for count in 0..<bytes.count where Preview(bytes.prefix(count)) != nil {
        check(name, "a preview in the first \(count) bytes", nil)
    }
}

shows("a message", "96a3426f62919500a0a26869cf000001a2a6d7a4c0c201", "Bob", "hi")
shows(
    "messages in a group",
    "96a547726f7570929500a3416e6ea26869cf000001a2a6d7a4c0c2950aa3426f62a470737374cf000001a2a6d7a4c0c2cd012c",
    "Group", "Bob (privately): psst\nAnn: hi", unread: 300)
shows(
    "an action in a private message", "96a547726f757091950aa0ab2a20426f62207761766573cf000001a2a6d7a4c0c201",
    "Group", "* Bob waves (privately)")
shows("a file", "96a3426f62919505a0a970686f746f2e6a7067cf000001a2a6d7a4c0c201", "Bob", "\u{1F4CE} photo.jpg")
shows("a call", "96a3426f62919508a0a0cf000001a2a6d7a4c0c301", "Bob", "Video call")
shows("a missed call", "96a3426f62919509a0a0cf000001a2a6d7a4c0c201", "Bob", "Missed voice call")
shows("a friend request", "96a0919543a0a84974277320457665cf000001a2a6d7a4c0c201", "Friend request", "It's Eve")
shows("an invite", "96a3426f62919548a0a9426f6f6b20636c7562cf000001a2a6d7a4c0c201", "Bob", "Invited you to Book club")
// Somebody wrote this at 23:00 on the day before.
shows(
    "an old message", "96a3426f62919500a0af49276d2061742074686520646f6f72cf000001a2a5220580c201",
    "Bob", "[23/12/2026, 23:00] I'm at the door")
// A newer home sends more fields.
shows("new fields", "98a3426f62919700a0a26869cf000001a2a6d7a4c0c2a1780101a17992019102", "Bob", "hi")
texts.nickname = "Bobby"
shows("a nickname", "96a3426f62919500a0a26869cf000001a2a6d7a4c0c201", "Bobby", "hi")
texts.nickname = nil
texts.profile = "Work"
shows("two profiles", "96a3426f62919500a0a26869cf000001a2a6d7a4c0c201", "Bob (Work)", "hi")
check("nothing", Preview(Data()).map { _ in "a preview" }, nil)
check("not a preview", Preview(data("93010203")).map { _ in "a preview" }, nil)
check("deep nesting", Preview(Data(repeating: 0x91, count: 2000)).map { _ in "a preview" }, nil)

/// The content of preview.json.
struct Cases: Decodable {
    struct Line: Decodable {
        let kind: Int64
        let sender: String
        let text: String
        let time: Int64
        let video: Bool
    }
    struct Shown: Decodable {
        let account: String
        let graph: String
        let event: String
        let chat: String
        let lines: [Line]
        let unread: Int
    }
    struct Case: Decodable {
        let name: String
        let bytes: String
        let shown: Shown
    }
    let previews: [Case]
}

let cases = try JSONDecoder().decode(Cases.self, from: Data(contentsOf: URL(fileURLWithPath: CommandLine.arguments[1])))
for wanted in cases.previews {
    // The last byte is the end mark, which decrypt removes.
    let shown = Preview(data(wanted.bytes).dropLast()).map { preview in
        Cases.Shown(
            account: preview.account, graph: preview.graph, event: preview.event, chat: preview.chat,
            lines: preview.lines.map { line in
                Cases.Line(
                    kind: line.kind, sender: line.sender, text: line.text,
                    time: Int64((line.time.timeIntervalSince1970 * 1000).rounded()), video: line.video)
            },
            unread: preview.unread)
    }
    check(wanted.name, shown.map { "\($0)" }, "\(wanted.shown)")
}

print(failures == 0 ? "The push tests passed." : "\(failures) push tests failed.")
exit(failures == 0 ? 0 : 1)
