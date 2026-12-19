// rdar://177424839 (https://github.com/swiftlang/swift/issues/89251)
// RUN: %target-typecheck-verify-swift

func f(_: String) -> [UInt8] {
  fatalError()
}

func g(s: String) {
  let _: [UInt8] = s.map(f) // expected-error {{cannot convert value of type '(String) -> [UInt8]' to expected argument type '(String.Element) -> T' (aka '(Character) -> T')}}
}
