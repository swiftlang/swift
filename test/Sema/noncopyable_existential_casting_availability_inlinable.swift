// RUN: %target-typecheck-verify-swift -enable-library-evolution -parse-as-library -module-name Test -target %target-future-triple -target-min-inlining-version min -verify-additional-prefix inlining-
// RUN: %target-typecheck-verify-swift -enable-library-evolution -parse-as-library -module-name Test -target %target-future-triple -target-min-inlining-version target

// REQUIRES: OS=macosx

// A client can inline an @inlinable body while deploying to an older target
// than the library does, so a cast in such a body is checked against the
// minimum inlining target rather than the deployment target. The `inlining`
// expectations hold only when that minimum is older than the Swift 6.5
// runtime; with `-target-min-inlining-version target`, every function here is
// fine.
//
// The sources are non-'Copyable' generic parameters, which reach the same
// runtime entry point as a non-'Copyable' existential without also needing the
// extended existential support that the oldest targets lack.

public protocol P: ~Copyable {}
public struct NC: ~Copyable, P { public var t: Int }

// MARK: - Inlinable bodies are checked against the minimum inlining target

@inlinable
public func inlinableIs<T: ~Copyable>(_ value: borrowing T) -> Bool {
  // expected-inlining-note @-1 {{add '@available' attribute to enclosing global function}}
  return value is NC
  // expected-inlining-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-inlining-note @-2 {{add 'if #available' version check}}
}

@_alwaysEmitIntoClient
public func alwaysEmitIntoClientAs<T: ~Copyable>(_ value: consuming T) -> Int {
  // expected-inlining-note @-1 {{add '@available' attribute to enclosing global function}}
  if let n = value as? NC { return n.t }
  // expected-inlining-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-inlining-note @-2 {{add 'if #available' version check}}
  return -1
}

@inlinable
public func inlinablePattern<T: ~Copyable>(_ value: borrowing T) -> Int {
  // expected-inlining-note @-1 {{add '@available' attribute to enclosing global function}}
  switch value {
  case is NC: return 1
  // expected-inlining-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-inlining-note @-2 {{add 'if #available' version check}}
  default: return 0
  }
}

// MARK: - Availability satisfies the gate in an inlinable body too

@inlinable
@available(SwiftStdlib 6.5, *)
public func inlinableAvailable<T: ~Copyable>(_ value: borrowing T) -> Bool {
  return value is NC // no error
}

// An availability macro can't be used in an inlinable body, so this spells out
// a version at least as new as the Swift 6.5 runtime's.
@inlinable
public func inlinableVersionCheck<T: ~Copyable>(_ value: borrowing T) -> Bool {
  if #available(macOS 99.99, *) {
    return value is NC // no error
  }
  return false
}

// MARK: - Bodies that can't be inlined only need the deployment target

public func notInlinable<T: ~Copyable>(_ value: borrowing T) -> Bool {
  return value is NC // no error
}

@usableFromInline
internal func usableFromInlineOnly<T: ~Copyable>(_ value: borrowing T) -> Bool {
  return value is NC // no error
}
