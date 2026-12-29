// RUN: %target-typecheck-verify-swift

// https://github.com/swiftlang/swift/issues/95835
struct Decoder {
  func decode<T>(_ type: T.Type, from: Int) -> T { fatalError() }
  func decode<T>(_ type: T.Type, from: String) -> T { fatalError() }
}

func test(_ decoder: Decoder) {
  _ = decoder.decode(MissingType.self, from: 0) // expected-error {{cannot find 'MissingType' in scope}}
}

struct ThrowingDecoder {
  func decode<T: Decodable>(_ type: T.Type, from: Int) throws -> T { fatalError() }
  func decode<T: Decodable>(_ type: T.Type, from: String) throws -> T { fatalError() }
}

func testThrowing(_ decoder: ThrowingDecoder) {
  _ = try? decoder.decode(MissingType.self, from: 0) // expected-error {{cannot find 'MissingType' in scope}}
}
