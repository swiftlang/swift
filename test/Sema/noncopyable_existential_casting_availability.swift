// RUN: %target-typecheck-verify-swift -target %target-swift-6.4-abi-triple -verify-additional-prefix pre65-
// RUN: %target-typecheck-verify-swift -target %target-cpu-apple-macosx13.0 -verify-additional-prefix pre65- -verify-additional-prefix pre60-
// RUN: %target-typecheck-verify-swift -target %target-future-triple

// REQUIRES: OS=macosx

// Casting out of a non-'Copyable' existential needs runtime support that older
// runtimes lack: unwrapping the container by taking its payload rather than
// copying it, and -- for a type test -- answering without producing a value at
// all. An older runtime copies instead, which traps in the payload's copy value
// witness, so this has to be a compile-time error rather than a link failure or
// a crash.
//
// This file pins the diagnostic down on both sides of the Swift 6.5 runtime.
// The `pre65` expectations hold for the 6.4 runtime and for macOS 13, the
// oldest target that has `any P & ~Copyable` at all; the `pre60` ones only for
// the latter. The last run deploys to the future triple, since there's no
// valid triple for the 6.5 runtime until it ships in an announced OS; the
// `SwiftStdlib 6.5` availability checks below cover the boundary from above.
// Every other test of this feature passes -target %target-future-triple to
// stay out of the way of this diagnostic.

protocol P: ~Copyable {}

struct NC: ~Copyable, P { var t: Int }

// MARK: - Every cast form out of the existential is gated

func exprIs(_ box: borrowing any P & ~Copyable) -> Bool {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  return box is NC
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
}

func exprAsOptional(_ box: consuming any P & ~Copyable) -> Int {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  if let n = box as? NC { return n.t }
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
  return -1
}

func exprAsForced(_ box: consuming any P & ~Copyable) -> Int {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  return (box as! NC).t
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
}

func patternIs(_ box: borrowing any P & ~Copyable) -> Int {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  switch box {
  case is NC: return 1
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
  default: return -1
  }
}

func patternBinding(_ box: consuming any P & ~Copyable) -> Int {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  if case let n as NC = box { return n.t }
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
  return -1
}

func guardLetBinding(_ box: consuming any P & ~Copyable) -> Int {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  guard let n = box as? NC else { return -1 }
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
  return n.t
}

func switchConsumeBinding(_ box: consuming any P & ~Copyable) -> Int {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  switch consume box {
  case let n as NC: return n.t
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
  default: return -1
  }
}

// A cast in a closure is checked like one in the enclosing function.
func castInClosure(_ box: borrowing any P & ~Copyable) -> Bool {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  let test = { (b: borrowing any P & ~Copyable) -> Bool in b is NC }
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
  return test(box)
}

// A cast nested in an enum payload pattern is checked like a top-level one.
enum Holder: ~Copyable { case one(any P & ~Copyable) }

func enumPayloadPattern(_ h: consuming Holder) -> Bool {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  if case .one(is NC) = h { return true }
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
  return false
}

// MARK: - An Optional subject is gated like its payload

// SE-0572 singles this pattern out: it worked with the Swift 6.4 compiler and
// runtime, and needs the new runtime now.
func optionalSubjectPattern(_ o: consuming (any P & ~Copyable)?) -> Int {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  if case .some(let n as NC) = o { return n.t }
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
  return -1
}

// An Optional source is also a type with a non-'Copyable' generic argument,
// which needs the Swift 6.0 runtime besides.
func optionalSubjectIs(_ o: borrowing (any P & ~Copyable)?) -> Bool {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  // expected-pre60-note @-2 {{add '@available' attribute to enclosing global function}}
  return o is NC
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
  // expected-pre60-error @-3 {{runtime support for casting types with non-'Copyable' generic arguments is only available in macOS 15.0.0 or newer}}
  // expected-pre60-note @-4 {{add 'if #available' version check}}
}

// MARK: - Opting in

// The gate is ordinary availability, so @available narrows it without having to
// disable checking for the whole file...
@available(SwiftStdlib 6.5, *)
func availableEnough(_ box: borrowing any P & ~Copyable) -> Bool {
  return box is NC // no error
}

// ... and so does a version check.
func guardedByVersionCheck(_ box: consuming any P & ~Copyable) -> Int {
  if #available(SwiftStdlib 6.5, *) {
    if case let n as NC = box { return n.t } // no error
  }
  return -1
}

// MARK: - A copyable target needs no new runtime

// The gate asks whether the cast might have to move a non-'Copyable' payload out
// of the container, and a concrete 'Copyable' target cannot: a successful cast
// proves the payload was that type, so the copy an older runtime performs is
// legal, and a failed cast copies nothing, because tryCast() dispatches on the
// payload's metadata before touching its value. So these are allowed even here.
// noncopyable_casting_os_runtime.swift runs them against an older runtime.

struct CopyablePayload: P { var t: Int }

func copyableTargetIs(_ box: borrowing any P & ~Copyable) -> Bool {
  return box is CopyablePayload // no error
}

func copyableTargetAsOptional(_ box: consuming any P & ~Copyable) -> Int {
  if let c = box as? CopyablePayload { return c.t } // no error
  return -1
}

func copyableTargetAsForced(_ box: consuming any P & ~Copyable) -> Int {
  return (box as! CopyablePayload).t // no error
}

func copyableTargetPatternIs(_ box: borrowing any P & ~Copyable) -> Int {
  switch box {
  case is CopyablePayload: return 1 // no error
  default: return -1
  }
}

func copyableTargetBinding(_ box: consuming any P & ~Copyable) -> Int {
  if case let c as CopyablePayload = box { return c.t } // no error
  return -1
}

func copyableTargetFromGeneric<T: ~Copyable>(_ value: borrowing T) -> Bool {
  return value is CopyablePayload // no error
}

// MARK: - An existential target stays gated

// Even a 'Copyable' existential target is gated, because a non-'Copyable'
// payload can inhabit one: `any Q & ~Copyable` accepts it outright, and
// 'AnyObject' accepts anything by boxing it in '__SwiftValue', which copies.

protocol R: ~Copyable {}

func existentialTargetPatternIs(_ box: borrowing any P & ~Copyable) -> Int {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  switch box {
  case is any R & ~Copyable: return 1
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
  default: return -1
  }
}

// Runtime support for noncopyable type tests is only available with newer runtimes
func existentialTargetExprIs(_ box: borrowing any P & ~Copyable) -> Bool {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  return box is any R & ~Copyable
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
}

protocol Q {}
struct C: Q {}

func copyableExistentialTarget(_ box: borrowing any P & ~Copyable) -> Bool {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  return box is any Q
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
}

func anyObjectTarget(_ box: consuming any P & ~Copyable) -> AnyObject? {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  return box as? AnyObject
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
}

func anyTarget(_ box: consuming any P & ~Copyable) -> Any? {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  return box as? Any
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
}

// MARK: - A copyable existential is unaffected

func copyableExistential(_ box: any Q) -> Bool {
  return box is C // no error
}

// A `~Copyable` *protocol* whose existential is nonetheless copyable is also
// unaffected: what matters is the existential type, not the protocol's
// suppressed conformance.
struct CopyableConformer: P { var t: Int }

func copyableConformer(_ box: any P) -> Bool {
  return box is CopyableConformer // no error
}

// MARK: - A non-existential non-'Copyable' source is gated too

// A non-'Copyable' generic parameter reaches the same runtime entry point, and
// the older runtime's copying fallback traps on its value just the same.
func genericSource<T: ~Copyable>(_ value: consuming T) -> Int {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  if let n = value as? NC { return n.t }
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
  return -1
}

func genericToGeneric<T: ~Copyable, U: ~Copyable>(
  _ value: borrowing T, _: U.Type
) -> Bool {
  // expected-pre65-note @-3 {{add '@available' attribute to enclosing global function}}
  return value is U
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
}

func genericToExistential<T: ~Copyable>(_ value: borrowing T) -> Bool {
  // expected-pre65-note @-1 {{add '@available' attribute to enclosing global function}}
  return value is any P & ~Copyable
  // expected-pre65-error @-1 {{runtime support for casting out of a non-'Copyable' value is only available in}}
  // expected-pre65-note @-2 {{add 'if #available' version check}}
}

// MARK: - What needs no runtime call at all

// A cast the static types already satisfy makes no runtime call.
func staticallySatisfied(_ value: consuming NC) -> Int {
  if let n = value as? NC { return n.t }
  // expected-warning @-1 {{conditional cast from 'NC' to 'NC' always succeeds}}
  return -1
}

// Borrowing `type(of:)` only reads the payload's metadata.
func typeOfExistential(_ box: borrowing any P & ~Copyable) -> Bool {
  _ = type(of: box) // no error
  return true
}
