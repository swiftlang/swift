// Library for single_yield_functions_library_evolution.swift. Built with
// -enable-library-evolution, so clients can't see the layout of its
// non-frozen types.

public final class Tracked {
  public let name: String
  public init(_ name: String) { self.name = name }
  deinit { print("deinit \(name)") }
}

// Resilient: address-only in clients.
public struct ResilientStore {
  public var n = 0
  var tracked: Tracked

  public init(_ name: String) { tracked = Tracked(name) }

  public func owned() -> yield Tracked {
    print("resilient owned: begin")
    yield tracked
    print("resilient owned: end")
  }

  public func borrowed() -> yield borrow Tracked {
    print("resilient borrowed: begin")
    yield tracked
    print("resilient borrowed: end")
  }

  public mutating func mutable() -> yield inout Int {
    print("resilient mutable: begin")
    yield &n
    print("resilient mutable: end")
  }
}

// Frozen: clients know the layout, and can inline the @inlinable functions.
@frozen
public struct FrozenStore {
  public var n = 0
  public var tracked: Tracked

  public init(_ name: String) { tracked = Tracked(name) }

  public func borrowed() -> yield borrow Tracked {
    print("frozen borrowed: begin")
    yield tracked
    print("frozen borrowed: end")
  }

  public mutating func mutable() -> yield inout Int {
    print("frozen mutable: begin")
    yield &n
    print("frozen mutable: end")
  }

  @inlinable
  public func inlinableBorrowed() -> yield borrow Tracked {
    print("inlinable borrowed: begin")
    yield tracked
    print("inlinable borrowed: end")
  }

  @inlinable
  public mutating func inlinableMutable() -> yield inout Int {
    print("inlinable mutable: begin")
    yield &n
    print("inlinable mutable: end")
  }
}

// Resilient and noncopyable.
public struct ResilientResource: ~Copyable {
  public var name: String
  public init(_ name: String) { self.name = name }
  deinit { print("deinit \(name)") }
}

public struct ResilientTable: ~Copyable {
  var row = ResilientResource("row")

  public init() {}

  public borrowing func borrowedRow() -> yield borrow ResilientResource {
    print("row: begin")
    yield row
    print("row: end")
  }

  public mutating func mutableRow() -> yield inout ResilientResource {
    print("mutableRow: begin")
    yield &row
    print("mutableRow: end")
  }
}

// An owned yield of a resilient type.
public func makeStore(_ name: String) -> yield ResilientStore {
  print("makeStore: begin")
  yield ResilientStore(name)
  print("makeStore: end")
}

public func passInout(_ x: inout Int) -> yield inout Int {
  print("pass: begin")
  yield &x
  print("pass: end")
}

public func borrowedGeneric<T>(_ t: T) -> yield borrow T {
  print("generic: begin")
  yield t
  print("generic: end")
}

@inlinable
public func inlinableOwnedGeneric<T>(_ t: T) -> yield T {
  print("inlinable generic: begin")
  yield t
  print("inlinable generic: end")
}
