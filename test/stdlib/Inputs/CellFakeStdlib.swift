// Just enough definition here to test the behavior of referencing the names.

@_marker
public protocol Copyable {}

public struct Cell<Value: ~Copyable>: ~Copyable {
  init() {}
}
public typealias ConstCell<Value: ~Copyable> = Cell<Value>
public struct MutableCell<Value: ~Copyable>: ~Copyable {
  init() {}
}

public struct Int {}

// Make sure the stdlib is able to refer to its own declarations irrespective
// of feature flag settings.
public func referenceCell(x: borrowing Cell<Int>) {}
public func referenceConstCell(x: borrowing ConstCell<Int>) {}
public func referenceMutableCell(x: borrowing MutableCell<Int>) {}
