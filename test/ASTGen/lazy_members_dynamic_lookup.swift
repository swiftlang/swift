// A class nested in a type whose member list has not been built is still
// seen by dynamic lookup through `AnyObject`.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen -primary-file %t/use.swift %t/types.swift

// REQUIRES: objc_interop
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_ParserASTGen

//--- types.swift
struct Outer {
  class Inner {
    @objc func dynamicallyFound() {}
  }
}

//--- use.swift
func use(_ x: AnyObject) {
  x.dynamicallyFound?()
}
