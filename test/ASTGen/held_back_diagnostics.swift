// Parser and `#if` diagnostics inside a function body or member list that is
// built on demand are held back with the innermost such region, and emitted
// only when it is built.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Looking into `Used` builds its member list but not the body of `method`.
// RUN: not %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen -enable-bare-slash-regex -diagnostic-style=llvm -primary-file %t/use.swift %t/types.swift 2>&1 | %FileCheck %s --check-prefix=MEMBERS --implicit-check-not=error:

// Building every body reports everything.
// RUN: not %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen -enable-bare-slash-regex -diagnostic-style=llvm %t/use.swift %t/types.swift 2>&1 | %FileCheck %s --check-prefix=ALL

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_ParserASTGen

//--- use.swift
func use(_ x: Used) {
  _ = x.a
}

//--- types.swift
struct Used {
  var a: Int = ,
  func method() {
    #if canImport(A.B.C.D(_version: 1))
    #endif
    let x = 1 +
  }
  // What a body contains does not keep it from being built on demand.
  func regexBody() {
    _ = /x/
    let y = 1 +
  }
  // A local function is built with the body around it.
  func outer() {
    func local() {
      let z = 1 +
    }
  }
}

// MEMBERS-DAG: types.swift:2:16: error: expected expression in variable
// MEMBERS-DAG: types.swift:2:17: error: expected pattern in variable

// ALL-DAG: types.swift:2:16: error: expected expression in variable
// ALL-DAG: types.swift:4:19: error: expected module name
// ALL-DAG: types.swift:6:16: error: expected expression after operator
// ALL-DAG: types.swift:11:16: error: expected expression after operator
// ALL-DAG: types.swift:16:18: error: expected expression after operator
