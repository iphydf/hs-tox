import Security
import UserNotifications
import os

/// The user only sees "New message" if something goes wrong. The log says why.
let log = Logger(subsystem: Bundle.main.bundleIdentifier ?? "push", category: "push")

/// iOS runs this for each push before showing it, also when hTox is closed. It
/// shows "New message" if we don't change that.
final class NotificationService: UNNotificationServiceExtension {
    override func didReceive(
        _ request: UNNotificationRequest,
        withContentHandler contentHandler: @escaping (UNNotificationContent) -> Void
    ) {
        guard let content = request.content.mutableCopy() as? UNMutableNotificationContent else {
            return contentHandler(request.content)
        }
        deleteExpiredKeys()
        if let (account, message) = opened(content.userInfo["push"]) {
            if let preview = Preview(message), preview.account == account, !preview.lines.isEmpty {
                show(preview, in: content)
            } else {
                // The home sends 0 bytes if previews are off.
                log.notice("No preview in a message with \(message.count) bytes")
            }
        }
        contentHandler(content)
    }

    /// Decrypt a push with the key of one of the accounts.
    private func opened(_ push: Any?) -> (account: String, message: Data)? {
        guard let text = push as? String, let push = Data(base64Encoded: text) else {
            log.error("A push without a message")
            return nil
        }
        let keys = Shared.names().filter { $0.contains("/key/") }
        for name in keys {
            if let key = Shared.value(name), let message = decrypt(push, key: key) {
                return (String(name.prefix(while: { $0 != "/" })), message)
            }
        }
        log.error("None of our \(keys.count) keys can decrypt a push with \(push.count) bytes")
        return nil
    }

    private func show(_ preview: Preview, in content: UNMutableNotificationContent) {
        let account = preview.account
        var texts = Texts(nickname: Shared.text("\(account)/name/\(preview.graph)"))
        if Shared.names().filter({ $0.hasSuffix("/profile") }).count > 1 {
            texts.profile = Shared.text("\(account)/profile") ?? ""
        }
        content.title = texts.title(preview)
        content.body = texts.body(preview)
        content.threadIdentifier = preview.graph
        content.userInfo["key"] = "\(account)/\(preview.graph)/\(preview.event)"

        // The icon shows the messages of all accounts. We don't count calls and
        // requests. If we set it to 0, iOS may remove the notification again.
        Shared.set("\(account)/unread", String(preview.unread))
        let unread = Shared.names().filter { $0.hasSuffix("/unread") }.compactMap { Shared.text($0).flatMap { Int($0) } }
        content.badge = max(1, unread.reduce(0, +)) as NSNumber
    }

    /// Names of keys end with an expiry time. It's 0 for the current key.
    private func deleteExpiredKeys() {
        for name in Shared.names() where name.contains("/key/") {
            if let expires = name.split(separator: "/").last.flatMap({ Double($0) }), expires > 0,
                expires < Date().timeIntervalSince1970 {
                Shared.remove(name)
            }
        }
    }
}

/// The values from hTox in our Keychain group. Their names start with the account
/// in hex.
enum Shared {
    private static func query(_ name: String? = nil, _ more: [String: Any] = [:]) -> [String: Any] {
        var query = more
        query[kSecClass as String] = kSecClassGenericPassword
        query[kSecAttrService as String] = "extension"
        if let name { query[kSecAttrAccount as String] = name }
        return query
    }

    static func names() -> [String] {
        let all = query(nil, [kSecMatchLimit as String: kSecMatchLimitAll, kSecReturnAttributes as String: true])
        return (find(all) as? [[String: Any]] ?? []).compactMap { $0[kSecAttrAccount as String] as? String }
    }

    static func value(_ name: String) -> Data? {
        find(query(name, [kSecReturnData as String: true])) as? Data
    }

    private static func find(_ query: [String: Any]) -> CFTypeRef? {
        var found: CFTypeRef?
        let status = SecItemCopyMatching(query as CFDictionary, &found)
        if status != errSecSuccess && status != errSecItemNotFound {
            log.error("Can't read the Keychain (\(status))")
        }
        return found
    }

    static func text(_ name: String) -> String? {
        value(name).map { String(decoding: $0, as: UTF8.self) }
    }

    static func set(_ name: String, _ text: String) {
        var data: [String: Any] = [kSecValueData as String: Data(text.utf8)]
        if SecItemUpdate(query(name) as CFDictionary, data as CFDictionary) == errSecItemNotFound {
            data[kSecAttrAccessible as String] = kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly
            SecItemAdd(query(name, data) as CFDictionary, nil)
        }
    }

    static func remove(_ name: String) {
        SecItemDelete(query(name) as CFDictionary)
    }
}
