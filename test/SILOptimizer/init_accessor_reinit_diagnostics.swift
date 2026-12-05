// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %t/reinit.swift -o /dev/null
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %t/reinit.swift -o /dev/null -enable-sil-opaque-values
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %t/delegating.swift -o /dev/null
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %t/delegating.swift -o /dev/null -enable-sil-opaque-values
// RUN: %if objc_interop %{ %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %t/objc.swift -o /dev/null %}
// RUN: %if objc_interop %{ %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %t/objc.swift -o /dev/null -enable-sil-opaque-values %}
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %t/class.swift -o /dev/null
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %t/class.swift -o /dev/null -enable-sil-opaque-values
// SILGen reads `self` in a class convenience init with `load_borrow` in Swift 4
// mode (lit's default) and for a final class, and with `load [copy]` otherwise.
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %t/class.swift -o /dev/null -swift-version 5
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -verify -module-name m %t/class.swift -o /dev/null -swift-version 5 -enable-sil-opaque-values

// Re-initializing an init accessor property that has no setter. Such a
// property behaves like a `let`: once it's initialized, a second assignment
// would need a setter, so it's an error.
//
// DI rejects it, and RawSILInstLowering must then drop the `assign_or_init`
// (destroying its value) rather than leave it behind: under opaque values,
// AddressLowering still runs after DI's error and can't handle a leftover
// `assign_or_init` of an address-only value. The generic properties below
// exercise that.

//--- reinit.swift

// A second assignment in an ordinary initializer.
class Base<T: Collection> {
  private var _v: T
  var data: T {
    @storageRestrictions(initializes: _v)
    init { _v = newValue }
    get { _v }
  }
  init(reinit: T) {
    self.data = reinit
    self.data = reinit // expected-error {{immutable value 'data' may only be initialized once}}
  }
}

struct GenericReinit<T> {
  var _v: T
  var v: T {
    @storageRestrictions(initializes: _v)
    init { _v = newValue }
    get { _v }
  }
  init(first: T, second: T) {
    self.v = first
    self.v = second // expected-error {{immutable value 'v' may only be initialized once}}
  }
}

//--- delegating.swift

// An assignment after a delegating `self.init`: `self`, and so the property,
// is already initialized.
struct Delegating {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
  init(v: Int) { self.x = v }
  init() {
    self.init(v: 0)
    self.x = 1 // expected-error {{immutable value 'x' may only be initialized once}}
  }
}

struct DelegatingGeneric<T> {
  var _x: T
  var x: T {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
  init(v: T) { self.x = v }
  init(first: T, second: T) {
    self.init(v: first)
    self.x = second // expected-error {{immutable value 'x' may only be initialized once}}
  }
}

// With a setter, the assignment after `self.init` is an ordinary "set".
struct DelegatingWithSetter {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
    set { _x = newValue }
  }
  init(v: Int) { self.x = v }
  init() {
    self.init(v: 0)
    self.x = 1
  }
}

//--- objc.swift

// An `@objc` delegating initializer: `self` is `[delegatingselfallocated]`,
// which DI checks with its class-init use collector.
import Foundation

class DelegatingObjC: NSObject {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
  init(v: Int) {
    self.x = v
    super.init()
  }
  override convenience init() {
    self.init(v: 0)
    self.x = 1 // expected-error {{immutable value 'x' may only be initialized once}}
  }
}

//--- class.swift

// Class convenience initializers. SILGen loads `self` from its box before the
// `assign_or_init` (`load_borrow` or `load [copy]`), and upcasts it for an
// inherited property; DI must still check the assignment itself.
class DelegatingClass {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
  init(v: Int) { self.x = v }
  convenience init() {
    self.init(v: 0)
    self.x = 1 // expected-error {{immutable value 'x' may only be initialized once}}
  }
  // Before `self.init`, the existing error, reported once.
  convenience init(early: Int) {
    self.x = early // expected-error {{'self' used before 'self.init' call or assignment to 'self'}}
    self.init(v: 0)
  }
}

class DelegatingClassGeneric<T> {
  var _x: T
  var x: T {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
  init(v: T) { self.x = v }
  convenience init(first: T, second: T) {
    self.init(v: first)
    self.x = second // expected-error {{immutable value 'x' may only be initialized once}}
  }
}

final class DelegatingFinal<T> {
  var _x: T
  var x: T {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
  init(v: T) { self.x = v }
  convenience init(first: T, second: T) {
    self.init(v: first)
    self.x = second // expected-error {{immutable value 'x' may only be initialized once}}
  }
}

// An inherited property: `self` is upcast to the base class.
class Inherited: DelegatingClass {
  init() { super.init(v: 0) }
  convenience init(w: Int) {
    self.init()
    self.x = w // expected-error {{immutable value 'x' may only be initialized once}}
  }
  convenience init(early: Int) {
    self.x = early // expected-error {{'self' used before 'self.init' call or assignment to 'self'}}
    self.init()
  }
}
