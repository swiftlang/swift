// RUN: %target-typecheck-verify-swift -parse-stdlib -module-name Swift -enable-experimental-feature CollectionLiteralsWithOwnership

// REQUIRES: swift_feature_CollectionLiteralsWithOwnership

// A standard library that predates the ownership-aware array literal
// protocols, such as one from an older SDK, only declares
// ExpressibleByArrayLiteral. Array literals use it even when the feature is
// enabled.

public struct Array<Element> { }

public protocol ExpressibleByArrayLiteral {
  associatedtype ArrayLiteralElement
  init(arrayLiteral elements: ArrayLiteralElement...)
}

public struct Int64 { }

public struct Bag: ExpressibleByArrayLiteral {
  public init(arrayLiteral elements: Int64...) { }
}

func make(_ x: Int64) -> Bag {
  return [x, x]
}

func makeEmpty() -> Bag {
  return []
}
