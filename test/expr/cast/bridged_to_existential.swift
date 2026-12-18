// RUN: %target-swift-frontend %clang-importer-sdk -typecheck %s -verify

// REQUIRES: objc_interop

// `x as P` can bridge `x` to its Objective-C class and convert that object to
// `P`.  A dynamic cast doesn't always do the same.  The runtime bridges an
// `Error` to `NSError` only for an `NSError` or `NSObject` destination, and it
// bridges an `_ObjectiveCBridgeable` value only for a class-bound destination.
// Don't claim a dynamic cast always succeeds when the runtime won't bridge it.
// (rdar://195116718)

import Foundation

// Only the Objective-C classes conform, like `CustomStringConvertible` with
// the real SDK.
protocol Describable {}
extension NSError: Describable {}
extension NSString: Describable {}

enum Plain: Error { case a }

func errorExistential(
  _ e: any Error, _ oe: (any Error)?, _ errors: [any Error],
  _ errorsByName: [String: any Error]
) {
  _ = e is Describable
  _ = e as? Describable
  _ = e as! Describable
  _ = e is NSObjectProtocol
  _ = e is NSError & Describable

  _ = oe is Describable
  _ = oe as? Describable?

  _ = errors is [Describable]
  _ = errors as? [Describable]
  _ = errorsByName is [NSString: Describable]

  switch e {
  case is Describable: break
  default: break
  }
  if case is Describable = e {}
  do { throw e } catch let d as Describable { _ = d } catch {}
}

func concreteError(_ p: Plain) {
  _ = p is Describable
  _ = p as? Describable
  _ = p is NSObjectProtocol
}

func genericError<T: Error>(_ t: T) {
  _ = t is Describable
}

func bridgedValue(_ s: String, _ strings: [String]) {
  // The destination isn't class-bound, so the runtime doesn't bridge `s`.
  _ = s is Describable
  _ = s as? Describable
  _ = strings is [Describable]
}

// The explicit coercions still bridge.
func coercions(_ e: any Error, _ p: Plain, _ s: String) {
  let _: Describable = e as Describable
  let _: Describable = p as Describable
  let _: Describable = s as Describable
}

// The runtime takes these bridges, so they still always succeed.
func alwaysSucceeds(
  _ e: any Error, _ p: Plain, _ errors: [any Error], _ s: String,
  _ strings: [String]
) {
  _ = e is NSError // expected-warning {{'is' test is always true}}
  _ = e is NSObject // expected-warning {{'is' test is always true}}
  _ = p is NSError // expected-warning {{'is' test is always true}}
  _ = p as? NSObject // expected-warning {{conditional cast from 'Plain' to 'NSObject' always succeeds}}
  _ = errors is [NSError] // expected-warning {{'is' test is always true}}
  _ = s is NSString // expected-warning {{'is' test is always true}}
  _ = s is NSCopying // expected-warning {{'is' test is always true}}
  _ = s as? NSCopying // expected-warning {{conditional cast from 'String' to 'any NSCopying' always succeeds}}
  _ = strings is [NSCopying] // expected-warning {{'is' test is always true}}
}
