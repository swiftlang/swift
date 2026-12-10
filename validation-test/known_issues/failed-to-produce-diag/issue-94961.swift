// rdar://194191429 (https://github.com/swiftlang/swift/issues/94961)
// RUN: %target-typecheck-verify-swift

enum ByteSpan: ~Escapable { case empty }

enum SocketError: Error { case failed }

struct Message {
  func withByteSpan<R>(_ body: (ByteSpan) -> R) -> R { fatalError() }
}

struct Socket {
  func tryWrite(from span: ByteSpan) throws(SocketError) -> Int { 0 }
  func tryWrite(from bytes: UnsafeRawBufferPointer) throws(SocketError) -> Int { 0 }
}

func send(socket: Socket, msg: Message) throws {
  let written = try socket.tryWrite(from: msg.withByteSpan { $0 }) // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
  _ = written
}
