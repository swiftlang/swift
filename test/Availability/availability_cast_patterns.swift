// Check that we properly diagnose casts (including pattern matches)
// that require certain runtime support.
//
// macOS 13 added:
//   Support for extended existentials (`any P & ~Copyable`, `any P & ~Escapable`)
//   as the source or target of a cast, and parameterized protocol
//   types (`any Sequence<Int>`)
//
// macOS 15 added:
//   Support for casting types with suppressed generic arguments (`Tag<NC>`)
//   and typed throws function types (`() throws(E) -> Void`)
//
// SE-0572 added casting support for non-Copyable values in an even newer
// runtime. noncopyable_existential_casting_availability.swift covers that.

// RUN: %target-typecheck-verify-swift -target %target-cpu-apple-macosx12.0 -verify-additional-prefix below13- -verify-additional-prefix below15-
// RUN: %target-typecheck-verify-swift -target %target-cpu-apple-macosx14.0 -verify-additional-prefix below15-
// RUN: %target-typecheck-verify-swift -target %target-cpu-apple-macosx15.0

// REQUIRES: OS=macosx

protocol P: ~Copyable, ~Escapable {}
struct CP: P { var t: Int }

struct NC: ~Copyable {}

/// `Copyable` even though its argument isn't, so it can be cast, and the cast
/// exercises the generic-argument gate.
struct Tag<T: ~Copyable> { var n = 0 }

struct E: Error {}

// MARK: - A ~Copyable existential source: support begins in macOS 13

func noncopyableExistentialExpr(_ b: borrowing any P & ~Copyable) -> Bool {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  return b is CP
  // expected-below13-error @-1 {{runtime support for casting a non-'Copyable' existential is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
}

func noncopyableExistentialSwitch(_ b: borrowing any P & ~Copyable) -> Bool {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  switch b {
  case is CP: return true
  // expected-below13-error @-1 {{runtime support for casting a non-'Copyable' existential is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
  default: return false
  }
}

func noncopyableExistentialIfCase(_ b: consuming any P & ~Copyable) -> Int {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  if case let c as CP = b { return c.t }
  // expected-below13-error @-1 {{runtime support for casting a non-'Copyable' existential is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
  return 0
}

func noncopyableExistentialOptional(_ o: consuming (any P & ~Copyable)?) -> Int {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  if case .some(let c as CP) = o { return c.t }
  // expected-below13-error @-1 {{runtime support for casting a non-'Copyable' existential is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
  return 0
}

// MARK: - A ~Escapable existential source: support begins with macOS 13

func nonescapableExistentialExpr(_ b: borrowing any P & ~Escapable) -> Bool {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  return b is CP
  // expected-below13-error @-1 {{runtime support for casting a non-'Escapable' existential is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
}

func nonescapableExistentialSwitch(_ b: borrowing any P & ~Escapable) -> Bool {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  switch b {
  case is CP: return true
  // expected-below13-error @-1 {{runtime support for casting a non-'Escapable' existential is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
  default: return false
  }
}

// MARK: - A source with a ~Copyable generic argument: support begins in macOS 15

// A generic target keeps Sema from deciding these statically.
func noncopyableArgumentExpr<T>(_ x: Tag<NC>, _: T.Type) -> Bool {
  // expected-below15-note @-1 {{add '@available' attribute to enclosing global function}}
  return x is T
  // expected-below15-error @-1 {{runtime support for casting types with non-'Copyable' generic arguments is only available in macOS 15.0.0 or newer}}
  // expected-below15-note @-2 {{add 'if #available' version check}}
}

func noncopyableArgumentSwitch<T>(_ x: Tag<NC>, _: T.Type) -> Bool {
  // expected-below15-note @-1 {{add '@available' attribute to enclosing global function}}
  switch x {
  case is T: return true
  // expected-below15-error @-1 {{runtime support for casting types with non-'Copyable' generic arguments is only available in macOS 15.0.0 or newer}}
  // expected-below15-note @-2 {{add 'if #available' version check}}
  default: return false
  }
}

func noncopyableArgumentIfCase<T>(_ x: Tag<NC>, _: T.Type) -> T? {
  // expected-below15-note @-1 {{add '@available' attribute to enclosing global function}}
  if case let t as T = x { return t }
  // expected-below15-error @-1 {{runtime support for casting types with non-'Copyable' generic arguments is only available in macOS 15.0.0 or newer}}
  // expected-below15-note @-2 {{add 'if #available' version check}}
  return nil
}

// MARK: - A parameterized protocol target: support begins in macOS 13

func parameterizedTargetExpr(_ x: Any) -> Bool {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  return x is any Sequence<Int>
  // expected-below13-error @-1 {{runtime support for parameterized protocol types is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
}

func parameterizedTargetSwitch(_ x: Any) -> Bool {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  switch x {
  case is any Sequence<Int>: return true
  // expected-below13-error @-1 {{runtime support for parameterized protocol types is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
  default: return false
  }
}

func parameterizedTargetIfCase(_ x: Any) -> Int {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  if case let s as any Sequence<Int> = x { return s.underestimatedCount }
  // expected-below13-error @-1 {{runtime support for parameterized protocol types is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
  return 0
}

// MARK: - A typed throws function target: support begins in macOS 15

func typedThrowsTargetExpr(_ x: Any) -> Bool {
  // expected-below15-note @-1 {{add '@available' attribute to enclosing global function}}
  return x is () throws(E) -> Void
  // expected-below15-error @-1 {{runtime support for typed throws function types is only available in macOS 15.0.0 or newer}}
  // expected-below15-note @-2 {{add 'if #available' version check}}
}

func typedThrowsTargetSwitch(_ x: Any) -> Bool {
  // expected-below15-note @-1 {{add '@available' attribute to enclosing global function}}
  switch x {
  case is () throws(E) -> Void: return true
  // expected-below15-error @-1 {{runtime support for typed throws function types is only available in macOS 15.0.0 or newer}}
  // expected-below15-note @-2 {{add 'if #available' version check}}
  default: return false
  }
}

// MARK: - Availability markings should allow these to compile

@available(macOS 15.0, *)
func guardedByAttribute<T>(_ b: borrowing any P & ~Escapable, _ x: Tag<NC>,
                           _ y: Any, _: T.Type) -> Int {
  switch b { case is CP: break; default: break }
  switch x { case is T: break; default: break }
  switch y { case is any Sequence<Int>: break; default: break }
  switch y { case is () throws(E) -> Void: break; default: break }
  return 0
}

func guardedByVersionCheck<T>(_ b: borrowing any P & ~Escapable, _ x: Tag<NC>,
                              _ y: Any, _: T.Type) -> Int {
  if #available(macOS 15.0, *) {
    switch b { case is CP: break; default: break }
    switch x { case is T: break; default: break }
    switch y { case is any Sequence<Int>: break; default: break }
    switch y { case is () throws(E) -> Void: break; default: break }
  }
  return 0
}

// MARK: - A pattern that doesn't involve extended existentials, generics, or ~Copyable works in every version

// A source and target that need nothing new.
protocol Q {}
struct CQ: Q {}
func plainPattern(_ x: any Q) -> Bool {
  switch x { case is CQ: return true; default: return false }
}

// MARK: - A pattern resolved as a coercion is gated too

// SILGen still emits a dynamic cast for this pattern, and that cast needs the
// target's metadata.
func coercionPattern(_ x: [Int]) -> Int {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  switch x {
  case let s as any Sequence<Int>: return s.underestimatedCount
  // expected-below13-error @-1 {{runtime support for parameterized protocol types is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
  }
}

// MARK: - A target that suppresses Copyable or Escapable: support starts with macOS 13

// Producing the metadata of such an existential needs the same runtime support
// as casting from one, whether the cast is an expression or a pattern.
func noncopyableExistentialTargetExpr(_ x: Any) -> Bool {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  return x is any P & ~Copyable
  // expected-below13-error @-1 {{runtime support for casting a non-'Copyable' existential is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
}

func noncopyableExistentialTargetSwitch(_ x: Any) -> Bool {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  switch x {
  case is any P & ~Copyable: return true
  // expected-below13-error @-1 {{runtime support for casting a non-'Copyable' existential is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
  default: return false
  }
}

func nonescapableExistentialTargetExpr(_ x: Any) -> Bool {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  return x is any P & ~Escapable
  // expected-below13-error @-1 {{runtime support for casting a non-'Escapable' existential is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
}

// An existential nested in the target needs its metadata just the same.
func optionalNoncopyableExistentialTarget(_ x: Any) -> Bool {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  return x is (any P & ~Copyable)?
  // expected-below13-error @-1 {{runtime support for casting a non-'Copyable' existential is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
}

// When both sides need the same support, it's diagnosed once.
protocol R: ~Escapable {}
func nonescapableExistentialToNonescapableExistential(
  _ b: borrowing any P & ~Escapable
) -> Bool {
  // expected-below13-note @-3 {{add '@available' attribute to enclosing global function}}
  return b is any R & ~Escapable
  // expected-below13-error @-1 {{runtime support for casting a non-'Escapable' existential is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
}

// So is a target that also needs something at least as new: meeting that
// requirement meets this one too.
protocol PQ<A>: ~Copyable { associatedtype A }

func parameterizedNoncopyableExistentialTarget(_ x: Any) -> Bool {
  // expected-below13-note @-1 {{add '@available' attribute to enclosing global function}}
  return x is any PQ<Int> & ~Copyable
  // expected-below13-error @-1 {{runtime support for parameterized protocol types is only available in macOS 13.0.0 or newer}}
  // expected-below13-note @-2 {{add 'if #available' version check}}
}

func typedThrowsWithNoncopyableExistentialTarget(_ x: Any) -> Bool {
  // expected-below15-note @-1 {{add '@available' attribute to enclosing global function}}
  return x is () throws(E) -> any P & ~Copyable
  // expected-below15-error @-1 {{runtime support for typed throws function types is only available in macOS 15.0.0 or newer}}
  // expected-below15-note @-2 {{add 'if #available' version check}}
}
