// RUN: %target-typecheck-verify-swift -swift-version 6 -enable-experimental-feature Lifetimes
// RUN: %target-typecheck-verify-swift -swift-version 5 -enable-upcoming-feature InferSendableFromCaptures -enable-experimental-feature Lifetimes

// REQUIRES: swift_feature_InferSendableFromCaptures
// REQUIRES: swift_feature_Lifetimes

struct NC: ~Copyable {
  var stored: Int = 0
  var count: Int { 0 }
}

struct GenericNC<T>: ~Copyable {
  var count: Int { 0 }
}

struct NE: ~Escapable {
  var count: Int { 0 }
  @_lifetime(immortal)
  init() {}
}

struct C {
  var count: Int { 0 }
}

// A key path inferred to be Sendable must still diagnose a root type that
// is not Copyable or Escapable.
let nc = \NC.count // expected-error {{key path cannot refer to non-'Copyable' type 'NC'}}
let genericNC = \GenericNC<Int>.count // expected-error {{key path cannot refer to non-'Copyable' type 'GenericNC<Int>'}}
let ne = \NE.count // expected-error {{key path cannot refer to non-'Escapable' type 'NE'}}

// https://github.com/swiftlang/swift/issues/90194
let writableNC = \NC.stored // expected-error {{key path cannot refer to non-'Copyable' type 'NC'}}

let c = \C.count
