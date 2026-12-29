// RUN: %target-typecheck-verify-swift -enable-experimental-feature Reparenting -target %target-cpu-apple-macosx13

// REQUIRES: OS=macosx

// REQUIRES: swift_feature_Reparenting

// An always-available conformance to a protocol that inherits reparentable
// protocols may find its conformances to those protocols in less-available
// extensions, as long as those extensions are no less available than the
// reparentable protocols (and any @reparented extension that introduced the
// inheritance).

@available(macOS 99, *)
@reparentable
public protocol Elements {
  associatedtype Element
}

@available(macOS 99, *)
@reparentable
public protocol Consuming: Elements {
  init(consuming: Element)
}

@available(macOS 99, *)
@reparentable
public protocol Borrowing: Elements {
  init(borrowing: Element)
}

public protocol Legacy: Consuming {
  associatedtype Element
  init(legacy: Element)
}

@available(macOS 99, *)
extension Legacy: @reparented Consuming { }

@available(macOS 99, *)
extension Consuming where Self: Legacy {
  public init(consuming e: Element) { self.init(legacy: e) }
}

// No explicit conformances to the reparentable protocols.
public struct A: Legacy {
  public init(legacy: Int) {}
}

// Explicit conformance to the reparentable grandparent.
public struct B: Legacy {
  public init(legacy: Int) {}
}

@available(macOS 99, *)
extension B: Elements { }

// Explicit conformance to the reparentable parent.
public struct C: Legacy {
  public init(legacy: Int) {}
}

@available(macOS 99, *)
extension C: Consuming { }

// Explicit conformance to a sibling of the parent.
public struct D: Legacy {
  public init(legacy: Int) {}
}

@available(macOS 99, *)
extension D: Borrowing {
  public init(borrowing: Int) {}
}

// An explicit conformance that is less available than the reparentable
// protocol itself is still diagnosed.
public struct E: Legacy { // expected-warning {{conformance of 'E' to 'Elements' is only available in macOS 100 or newer; this is an error in the Swift 6 language mode}}
  // expected-note@-1 {{add '@available' attribute to enclosing struct}}
  public init(legacy: Int) {}
}

@available(macOS 100, *)
extension E: Elements { }

// The @reparented extension can establish the inheritance later than the
// reparentable protocol was introduced.
@available(macOS 98, *)
@reparentable
public protocol EarlyParent {
  func early()
}

public protocol LateChild: EarlyParent {
  func late()
}

@available(macOS 99, *)
extension LateChild: @reparented EarlyParent {
  public func early() { late() }
}

public struct F: LateChild {
  public func late() {}
}

@available(macOS 99, *)
extension F: EarlyParent { }

// ... but no later than that.
public struct G: LateChild { // expected-warning {{conformance of 'G' to 'EarlyParent' is only available in macOS 100 or newer; this is an error in the Swift 6 language mode}}
  // expected-note@-1 {{add '@available' attribute to enclosing struct}}
  public func late() {}
}

@available(macOS 100, *)
extension G: EarlyParent { }

// Inheritance from a protocol that isn't reparentable is still checked
// against the conformance's availability.
public protocol Base { }
public protocol Derived: Base { }

public struct H: Derived { } // expected-warning {{conformance of 'H' to 'Base' is only available in macOS 99 or newer; this is an error in the Swift 6 language mode}}
  // expected-note@-1 {{add '@available' attribute to enclosing struct}}

@available(macOS 99, *)
extension H: Base { }
