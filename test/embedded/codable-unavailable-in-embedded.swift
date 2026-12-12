// Codable is not supported in Embedded Swift, but conformances that are
// @_unavailableInEmbedded should still be accepted. The synthesized witnesses
// only trap, and the stored properties are not required to be Codable. The
// CodingKeys enums are still synthesized, but are unavailable in Embedded
// Swift.

// RUN: %target-swift-frontend -emit-ir %s -enable-experimental-feature Embedded -wmo -o /dev/null
// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unrelated %s -enable-experimental-feature Embedded -D BAD

// REQUIRES: swift_feature_Embedded

struct A {}

@_unavailableInEmbedded
extension A: Codable {}

struct B {
  let a: A
  var x: Int
}

@_unavailableInEmbedded
extension B: Codable {}

@_unavailableInEmbedded
extension B {
  private static func keys() -> [CodingKeys] { [.a, .x] }
}

enum E {
  case a(Int)
  case b(y: A)
}

@_unavailableInEmbedded
extension E: Codable {}

@_unavailableInEmbedded
extension E {
  static func keys() {
    let _: [CodingKeys] = [.a, .b]
    let _: ACodingKeys = ._0
    let _: BCodingKeys = .y
  }
}

class C {
  var b: B? = nil
}

@_unavailableInEmbedded
extension C: Encodable {}

final class D {
  let x: Int
  init(x: Int) { self.x = x }
}

@_unavailableInEmbedded
extension D: Decodable {}

struct G<T> {
  var t: T
}

@_unavailableInEmbedded
extension G: Codable where T: Codable {}

@_unavailableInEmbedded
struct H: Codable {
  var b: B
}

struct Explicit {
  var p: Int
}

@_unavailableInEmbedded
extension Explicit: Codable {
  enum CodingKeys: CodingKey { case p }
}

#if BAD
struct X: Codable { } // expected-error{{'Codable' is unavailable: unavailable in embedded Swift}}

extension B {
  func useKeys() {
    let _: CodingKeys = .a // expected-error{{'CodingKeys' is unavailable: unavailable in embedded Swift}}
  }
}

extension E {
  func useKeys() {
    let _: BCodingKeys = .y // expected-error{{'BCodingKeys' is unavailable: unavailable in embedded Swift}}
  }
}
#endif

public func f() -> Int { B(a: A(), x: 1).x }
