// RUN: %target-typecheck-verify-swift -parse-stdlib -module-name Swift -enable-experimental-feature CollectionLiteralsWithOwnership

// REQUIRES: swift_feature_CollectionLiteralsWithOwnership

// A standard library that predates the ownership-aware array and dictionary
// literal protocols, such as one from an older SDK, only declares
// ExpressibleByArrayLiteral and ExpressibleByDictionaryLiteral. Array and
// dictionary literals use them even when the feature is enabled.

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

public protocol ExpressibleByDictionaryLiteral {
  associatedtype Key
  associatedtype Value
  init(dictionaryLiteral elements: (Key, Value)...)
}

public struct Table: ExpressibleByDictionaryLiteral {
  public init(dictionaryLiteral elements: (Int64, Int64)...) { }
}

func makeTable(_ x: Int64) -> Table {
  return [x: x]
}

func makeEmptyTable() -> Table {
  return [:]
}
