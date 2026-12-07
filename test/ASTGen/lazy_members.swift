// Member lists are built on demand: nothing asks for the members of a type in
// a secondary file that is not looked into, so a syntax error inside one is
// never reported.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen -primary-file %t/a.swift %t/b.swift

// RUN: not %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen -diagnostic-style=llvm -primary-file %t/c.swift %t/b.swift 2>&1 | %FileCheck %s

// Operator functions in a member list that has not been built, including those
// of nested types and of extensions inside `#if`, are still found.
// RUN: %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen -primary-file %t/use_operators.swift %t/operators.swift

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_ParserASTGen

//--- a.swift
func use(_ x: Int) {}

//--- b.swift
struct Unused {
  var a: Int = ,
}

//--- c.swift
func use(_ x: Unused) {
  _ = x.a
}

// CHECK: error: expected expression in variable

//--- operators.swift
infix operator +++
prefix operator ---

struct Direct {
  static func +++ (lhs: Direct, rhs: Direct) -> Direct { lhs }
}

struct Outer {
  struct Inner {
    static prefix func --- (x: Inner) -> Inner { x }
  }
}

#if false
#else
extension Direct {
  static func == (lhs: Direct, rhs: Direct) -> Bool { true }
}
#endif

//--- use_operators.swift
func use(_ d: Direct, _ i: Outer.Inner) {
  _ = d +++ d
  _ = ---i
  _ = d == d
}
