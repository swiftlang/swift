// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -emit-ir -o /dev/null %s -module-name thing \
// RUN:     -enable-library-evolution -validate-tbd-against-ir=all \
// RUN:     -enable-experimental-feature SingleYieldFunctions
// RUN: %target-swift-frontend -emit-ir -o /dev/null %s -module-name thing \
// RUN:     -validate-tbd-against-ir=all \
// RUN:     -enable-experimental-feature SingleYieldFunctions

// REQUIRES: swift_feature_SingleYieldFunctions

// Public single-yield functions use the callee-allocated coroutine ABI, so
// their coroutine function pointers are part of the TBD.

public func owned(_ x: Int) -> yield Int { yield x }
public func borrowed(_ x: String) -> yield borrow String { yield x }
public func mutable(_ x: inout Int) -> yield inout Int { yield &x }
public func generic<T>(_ t: T) -> yield borrow T { yield t }

@inlinable
public func inlinable<T>(_ t: T) -> yield T { yield t }

public struct Resilient {
  public var n = 0
  public func borrowedN() -> yield borrow Int { yield n }
  public mutating func mutableN() -> yield inout Int { yield &n }
  public static func make() -> yield Resilient { yield Resilient() }
}

@frozen
public struct Frozen {
  public var n = 0
  public func borrowedN() -> yield borrow Int { yield n }
  @inlinable
  public mutating func mutableN() -> yield inout Int { yield &n }
}

public final class C {
  public var n = 0
  public func borrowedN() -> yield borrow Int { yield n }
}

// With library evolution, the dispatch thunks of class methods and protocol
// requirements have coroutine function pointers too.
open class Base {
  public var n = 0
  public init() {}
  open func borrowedN() -> yield borrow Int { yield n }
  open func mutableN() -> yield inout Int { yield &n }
}

public protocol P {
  func borrowedN() -> yield borrow Int
}
