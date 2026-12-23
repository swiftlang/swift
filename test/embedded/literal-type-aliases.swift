// RUN: %target-swift-emit-ir -verify %s -enable-experimental-feature Embedded -wmo

// REQUIRES: swift_feature_Embedded

public struct Name: ExpressibleByStringLiteral {
  public init(unicodeScalarLiteral value: UnicodeScalarType) {}
  public init(extendedGraphemeClusterLiteral value: ExtendedGraphemeClusterType) {}
  public init(stringLiteral value: StringLiteralType) {}
}

public func names() -> [Name] {
  ["a", "e\u{301}", "name"]
}
