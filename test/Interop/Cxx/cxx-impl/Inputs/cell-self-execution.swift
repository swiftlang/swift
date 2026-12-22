import CellSelf

extension Ref<MutableCell<Counter>> {
  @cxx @implementation
  public func absorbTwice(_ x: Ref<Cell<CInt>>) {
    value.value.count = value.value.count &+ x.value.value
    value.value.count = value.value.count &+ x.value.value
  }

  @cxx @implementation
  public func which() -> CInt { 1 }

  @cxx @implementation
  public func bump(_ by: CInt) { value.value.count &+= by }

  @cxx @implementation
  public func bump(_ by: Double) { value.value.count &+= CInt(by) &* 10 }

  @cxx(renamedTarget) @implementation
  public func renamed() { value.value.count = 42 }

  @cxx @implementation
  public func absorb(_ other: Ref<Cell<Counter>>) {
    value.value.count &+= other.value.value.count
    value.value.count &+= other.value.value.count
  }
}

extension Ref where Value == Cell<Counter> {
  @cxx @implementation
  public func addTwice(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ value.value.count
    x.value.value = x.value.value &+ value.value.count
  }

  @cxx @implementation
  public func readAroundCallback(_ f: @convention(c) () -> Void) -> CInt {
    let first = value.value.count
    f()
    return first &* 100 &+ value.value.count
  }

  @cxx @implementation
  public func which() -> CInt { 0 }
}

// Swift calls the method through its imported declaration.
@cxx @implementation
public func callBump(_ counter: Ref<MutableCell<Counter>>, _ by: CInt) -> CInt {
  var copy = counter.value.value
  copy.bump(by)
  return copy.count
}

extension Ref<MutableCell<Vector>> {
  @cxx(`operator+=`) @implementation
  public func add(_ rhs: Ref<Cell<Vector>>) -> UnsafeMutablePointer<Vector> {
    value.value.x &+= rhs.value.value.x
    value.value.x &+= rhs.value.value.x
    return unsafe value.withUnsafeMutablePointer { unsafe $0 }
  }
}

extension Ref<Cell<Vector>> {
  @cxx(`operator==`) @implementation
  public func equals(_ rhs: Ref<Cell<Vector>>) -> Bool {
    value.value.x == rhs.value.value.x
  }
}

extension Ref<Cell<Holder>> {
  @cxx @implementation
  public func spread(_ k: CInt) -> Triple {
    let v = CLongLong(value.value.value)
    return Triple(a: v, b: v &+ CLongLong(k), c: v &* CLongLong(k))
  }
}

extension Ref<Cell<Shape>> {
  @cxx @implementation
  public func area() -> CInt { value.value.sides &* 10 }
}

extension Ref<MutableCell<Shape>> {
  @cxx @implementation
  public func grow(_ by: CInt) {
    unsafe value.unsafeBorrow.sides &+= by
  }
}

extension Ref<MutableCell<Tracked>> {
  @cxx @implementation
  public func touch() { unsafe value.unsafeBorrow.value &+= 1 }
}

extension Ref<MutableCell<geometry.Point>> {
  @cxx @implementation
  public func moveBy(_ dx: CInt) { value.value.x &+= dx }
}
