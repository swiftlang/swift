// Function bodies and member lists are built on demand: one that is skipped is
// never built, so nothing inside it is diagnosed. What it contains, such as a
// `#if` or `#sourceLocation`, does not change that.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Everything is diagnosed when everything is built, apart from what is in an
// unparsed `#if` region.
// RUN: not %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen -diagnostic-style=llvm %t/main.swift %t/other.swift 2>&1 | %FileCheck %s --check-prefix=BUILT --implicit-check-not=error:

// Nothing inside a skipped body or member list is. Code after a skipped body
// with a `#sourceLocation` is still diagnosed at the location it sets.
// RUN: not %target-swift-frontend -typecheck -enable-experimental-feature ParserASTGen -diagnostic-style=llvm -experimental-skip-all-function-bodies -primary-file %t/main.swift %t/other.swift 2>&1 | %FileCheck %s --check-prefix=SKIPPED --implicit-check-not=error:

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_ParserASTGen

//--- main.swift
struct S {
  func method() {
    let x = 1 +  // syntax error
  }
  init() { undefinedInInit() }
  var computed: Int {
    undefinedInGetter()
    return 0
  }
  var explicit: Int {
    get { undefinedInExplicitGetter() ; return 0 }
  }
}

class C {
  deinit { undefinedInDeinit() }
}

func free() { undefinedInFree() }

func withSourceLocation() {
  undefinedBeforeSourceLocation()
#sourceLocation(file: "virtual.swift", line: 100)
  undefinedAfterSourceLocation()
}
let mismatch: Int = "x"
#sourceLocation()

// The clauses of a `#if` that a newer compiler would take are not parsed, so
// their syntax errors are never diagnosed, whether or not the body is built.
func withUnparsedRegions() {
  #if compiler(>=99)
  let y = 1 +
  #elseif swift(>=99)
  func ;
  #else
  let z = 1
  #endif
}

//--- other.swift
// Nothing in main.swift looks into this type, so its members are never built
// when main.swift is the primary file.
struct NeverLookedInto {
  #if canImport(A.B.C.D(_version: 1))
  #endif
  #if true
  var x: Int = 1 +
  #endif
}

// BUILT-DAG: main.swift:3:{{[0-9]+}}: error: expected expression after operator
// BUILT-DAG: error: cannot find 'undefinedInInit' in scope
// BUILT-DAG: error: cannot find 'undefinedInDeinit' in scope
// BUILT-DAG: error: cannot find 'undefinedInGetter' in scope
// BUILT-DAG: error: cannot find 'undefinedInExplicitGetter' in scope
// BUILT-DAG: error: cannot find 'undefinedInFree' in scope
// BUILT-DAG: main.swift:22:3: error: cannot find 'undefinedBeforeSourceLocation' in scope
// BUILT-DAG: virtual.swift:100:3: error: cannot find 'undefinedAfterSourceLocation' in scope
// BUILT-DAG: virtual.swift:102:21: error: cannot convert value of type 'String' to specified type 'Int'
// BUILT-DAG: other.swift:4:17: error: expected module name
// BUILT-DAG: other.swift:7:19: error: expected expression after operator

// SKIPPED: virtual.swift:102:21: error: cannot convert value of type 'String' to specified type 'Int'
