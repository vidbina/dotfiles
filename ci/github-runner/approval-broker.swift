// Touch ID approval broker for the self-hosted runner (VID-855).
//
// Stays Swift: the Secure Enclave key and the LocalAuthentication prompt need
// CryptoKit and LocalAuthentication, which Python can't reach without pyobjc.
//
// Runs as the owner in their login (Aqua) session, as a LaunchAgent. The
// runner's pre-job hook sends it the job's facts; it shows them in a Touch ID
// prompt and, only if the owner presses, signs them with a Secure Enclave key
// that requires biometry on every use (no passcode fallback). The hook checks
// the signature against a public key pinned in the repo. Without a press there
// is no signature, so nobody else, an agent included, can approve a job.
//
//   github-runner-approval-broker init             create the key, print its public key
//   github-runner-approval-broker pubkey           print the public key again
//   github-runner-approval-broker serve <socket>   the LaunchAgent: answer the hook
//   github-runner-approval-broker request <socket> a manual client: stdin in, reply out
//
// The pre-job hook (job_started.py) speaks the same protocol itself: send the
// message, shut down the write side, read the reply up to EOF.
import CryptoKit
import Foundation
import LocalAuthentication
import Security

let header = "github-runner-approval-v1"
let promptTimeout: TimeInterval = 240  // the hook gives up at 300 s
let maxRequest = 1024

let keyDir = FileManager.default.homeDirectoryForCurrentUser
    .appendingPathComponent("Library/Application Support/github-runner-approval")
let keyBlob = keyDir.appendingPathComponent("key.blob")

func fail(_ msg: String) -> Never {
    FileHandle.standardError.write(("approval-broker: " + msg + "\n").data(using: .utf8)!)
    exit(1)
}

// The request is exactly the message to sign:
//   github-runner-approval-v1\nnonce=..\nrepo=..\nref=..\nsha=..\nactor=..\n
//   subject=..\nnfiles=..\npaths=..\n
// Every field is checked against a strict pattern, so the prompt shows exactly
// what gets signed. subject, nfiles and paths come from the push payload and
// are cleaned by the hook to the same character sets checked here.
let fields: [(String, String)] = [
    ("nonce", "^[0-9a-f]{32}$"),
    ("repo", "^[A-Za-z0-9._-]+/[A-Za-z0-9._-]+$"),
    ("ref", "^refs/heads/[A-Za-z0-9._/-]{1,200}$"),
    ("sha", "^[0-9a-f]{40}$"),
    ("actor", "^[A-Za-z0-9-]{1,39}$"),
    ("subject", "^[A-Za-z0-9 ._,:;()/#@+=?-]{0,72}$"),
    ("nfiles", "^[0-9]{1,6}$"),
    ("paths", "^([A-Za-z0-9._/?-]{1,60}( [A-Za-z0-9._/?-]{1,60}){0,2})?$"),
]

func parse(_ message: String) -> [String: String]? {
    let lines = message.split(separator: "\n", omittingEmptySubsequences: false).map(String.init)
    guard lines.count == fields.count + 2, lines.first == header, lines.last == "" else { return nil }
    var values: [String: String] = [:]
    for (i, (name, pattern)) in fields.enumerated() {
        let line = lines[i + 1]
        guard line.hasPrefix(name + "=") else { return nil }
        let value = String(line.dropFirst(name.count + 1))
        guard value.range(of: pattern, options: .regularExpression) != nil else { return nil }
        values[name] = value
    }
    return values
}

func accessControl() -> SecAccessControl {
    var err: Unmanaged<CFError>?
    guard let access = SecAccessControlCreateWithFlags(
        nil, kSecAttrAccessibleWhenUnlockedThisDeviceOnly,
        [.privateKeyUsage, .biometryCurrentSet], &err)
    else { fail("access control: \(String(describing: err?.takeRetainedValue()))") }
    return access
}

func loadKey(_ context: LAContext? = nil) throws -> SecureEnclave.P256.Signing.PrivateKey {
    let blob = try Data(contentsOf: keyBlob)
    if let context = context {
        return try SecureEnclave.P256.Signing.PrivateKey(
            dataRepresentation: blob, authenticationContext: context)
    }
    return try SecureEnclave.P256.Signing.PrivateKey(dataRepresentation: blob)
}

func initKey() {
    guard SecureEnclave.isAvailable else { fail("no Secure Enclave on this Mac") }
    if FileManager.default.fileExists(atPath: keyBlob.path) {
        fail("a key already exists at \(keyBlob.path); remove it first to make a new one")
    }
    do {
        try FileManager.default.createDirectory(
            at: keyDir, withIntermediateDirectories: true,
            attributes: [.posixPermissions: 0o700])
        let key = try SecureEnclave.P256.Signing.PrivateKey(accessControl: accessControl())
        FileManager.default.createFile(
            atPath: keyBlob.path, contents: key.dataRepresentation,
            attributes: [.posixPermissions: 0o600])
        print(key.publicKey.pemRepresentation)
    } catch {
        fail("could not create the key: \(error)")
    }
}

func printPublicKey() {
    do { print(try loadKey().publicKey.pemRepresentation) } catch { fail("no key: \(error)") }
}

// Sign one validated request. The Touch ID prompt appears when the key is
// used; it is cancelled after promptTimeout so an ignored prompt can't block
// the next job.
func approve(_ message: String) -> String {
    guard let v = parse(message) else { return "ERR malformed request" }
    let context = LAContext()
    context.touchIDAuthenticationAllowableReuseDuration = 0
    context.localizedFallbackTitle = ""
    let branch = v["ref"]!.replacingOccurrences(of: "refs/heads/", with: "")
    let more = Int(v["nfiles"]!)! > 3 ? " and more" : ""
    context.localizedReason =
        "run a CI job on this Mac: \(v["repo"]!) \(branch) at \(v["sha"]!.prefix(12)), pushed by \(v["actor"]!). "
        + "Head commit: \"\(v["subject"]!)\". \(v["nfiles"]!) files changed: \(v["paths"]!)\(more)"
    DispatchQueue.global().asyncAfter(deadline: .now() + promptTimeout) { context.invalidate() }
    do {
        let signature = try loadKey(context).signature(for: Data(message.utf8))
        return signature.derRepresentation.base64EncodedString()
    } catch {
        return "ERR not approved"
    }
}

// --- Unix socket plumbing ---------------------------------------------------

func socketAddress(_ path: String) -> sockaddr_un {
    var addr = sockaddr_un()
    addr.sun_family = sa_family_t(AF_UNIX)
    let capacity = MemoryLayout.size(ofValue: addr.sun_path)
    guard path.utf8.count < capacity else { fail("socket path too long: \(path)") }
    withUnsafeMutablePointer(to: &addr.sun_path) { ptr in
        ptr.withMemoryRebound(to: CChar.self, capacity: capacity) { _ = strncpy($0, path, capacity - 1) }
    }
    return addr
}

func withSockaddr<T>(_ addr: inout sockaddr_un, _ body: (UnsafePointer<sockaddr>, socklen_t) -> T) -> T {
    withUnsafePointer(to: &addr) {
        $0.withMemoryRebound(to: sockaddr.self, capacity: 1) {
            body($0, socklen_t(MemoryLayout<sockaddr_un>.size))
        }
    }
}

func readAll(_ fd: Int32, limit: Int) -> Data? {
    var data = Data()
    var buffer = [UInt8](repeating: 0, count: 512)
    while true {
        let n = read(fd, &buffer, buffer.count)
        if n < 0 { return nil }
        if n == 0 { return data }
        data.append(buffer, count: n)
        if data.count > limit { return nil }
    }
}

func writeAll(_ fd: Int32, _ text: String) {
    let bytes = Array(text.utf8)
    var offset = 0
    while offset < bytes.count {
        let n = bytes[offset...].withUnsafeBufferPointer { write(fd, $0.baseAddress, $0.count) }
        if n <= 0 { return }
        offset += n
    }
}

func serve(_ path: String) {
    signal(SIGPIPE, SIG_IGN)
    unlink(path)
    let fd = socket(AF_UNIX, SOCK_STREAM, 0)
    guard fd >= 0 else { fail("socket: \(errno)") }
    var addr = socketAddress(path)
    guard withSockaddr(&addr, { bind(fd, $0, $1) }) == 0 else { fail("bind \(path): \(errno)") }
    // The directory is the owner's and group _github-runner (set up by
    // nix-darwin), so the socket inherits that group: only the runner user
    // and the owner can connect.
    chmod(path, 0o660)
    guard listen(fd, 4) == 0 else { fail("listen: \(errno)") }
    while true {
        let client = accept(fd, nil, nil)
        if client < 0 { continue }
        var timeout = timeval(tv_sec: 5, tv_usec: 0)
        setsockopt(client, SOL_SOCKET, SO_RCVTIMEO, &timeout, socklen_t(MemoryLayout<timeval>.size))
        let reply: String
        if let data = readAll(client, limit: maxRequest), let message = String(data: data, encoding: .utf8) {
            reply = approve(message)
        } else {
            reply = "ERR unreadable request"
        }
        writeAll(client, reply + "\n")
        close(client)
    }
}

func request(_ path: String) {
    let input = FileHandle.standardInput.readDataToEndOfFile()
    guard input.count <= maxRequest, let message = String(data: input, encoding: .utf8) else {
        fail("request too large or not UTF-8")
    }
    let fd = socket(AF_UNIX, SOCK_STREAM, 0)
    guard fd >= 0 else { fail("socket: \(errno)") }
    var addr = socketAddress(path)
    guard withSockaddr(&addr, { connect(fd, $0, $1) }) == 0 else { fail("cannot reach the broker at \(path)") }
    writeAll(fd, message)
    shutdown(fd, SHUT_WR)
    guard let data = readAll(fd, limit: 4096), let reply = String(data: data, encoding: .utf8) else {
        fail("no reply from the broker")
    }
    print(reply.trimmingCharacters(in: .whitespacesAndNewlines))
}

let args = CommandLine.arguments
switch (args.count, args.count > 1 ? args[1] : "") {
case (2, "init"): initKey()
case (2, "pubkey"): printPublicKey()
case (3, "serve"): serve(args[2])
case (3, "request"): request(args[2])
default:
    fail("usage: github-runner-approval-broker init | pubkey | serve <socket> | request <socket>")
}
