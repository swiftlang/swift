import Cells

// Aliasing references and storage the body reaches otherwise.

@cxx @implementation
public func observe(_ a: Ref<MutableCell<CInt>>, _ b: Ref<MutableCell<CInt>>)
    -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

@cxx @implementation
public func readTwice(_ a: Ref<Cell<CInt>>,
                      _ b: Ref<MutableCell<CInt>>) -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

@cxx @implementation
public func observeGlobal(_ x: Ref<MutableCell<CInt>>) -> CInt {
  global = 5
  x.value.value = 7
  return global
}

@cxx @implementation
public func readGlobal(_ x: Ref<Cell<CInt>>) -> CInt {
  let before = x.value.value
  global = before &+ 1
  return x.value.value
}

@cxx @implementation
public func readAroundCallback(_ x: Ref<Cell<CInt>>) -> CInt {
  let before = x.value.value
  bump()
  return x.value.value &- before
}

@cxx @implementation
public func writeAroundCallback(_ x: Ref<MutableCell<CInt>>) -> CInt {
  x.value.value = 10
  bump()
  return x.value.value
}

// Non-trivial and move-only referents.

@cxx @implementation
public func readTracked(_ t: Ref<Cell<Tracked>>) -> CInt {
  return t.value.withUnsafePointer { $0.pointee.value }
}

@cxx @implementation
public func readTrackedRvalue(consuming t: Ref<Cell<Tracked>>) -> CInt {
  return t.value.withUnsafePointer { $0.pointee.value }
}

@cxx @implementation
public func bumpTracked(_ t: Ref<MutableCell<Tracked>>) {
  t.value.withUnsafeMutablePointer { $0.pointee.value += 1 }
}

@cxx @implementation
public func assignTracked(_ dst: Ref<MutableCell<Tracked>>,
                          _ src: Ref<Cell<Tracked>>) {
  dst.value.value = src.value.value
}

@cxx @implementation
public func readMoveOnly(_ m: Ref<Cell<MoveOnly>>) -> CInt {
  return m.value.withUnsafePointer { $0.pointee.value }
}

@cxx @implementation
public func bumpMoveOnly(_ m: Ref<MutableCell<MoveOnly>>) {
  m.value.withUnsafeMutablePointer { $0.pointee.value += 1 }
}

@cxx @implementation
public func replaceMoveOnly(_ m: Ref<MutableCell<MoveOnly>>, _ v: CInt) {
  m.value.set(MoveOnly(v))
}

// Pointer slots.

@cxx @implementation
public func reseatPtr(_ p: Ref<MutableCell<UnsafeMutablePointer<CInt>?>>,
                      _ to: UnsafeMutablePointer<CInt>?) {
  p.value.value = to
}

@cxx @implementation
public func readThroughPtr(_ p: Ref<Cell<UnsafeMutablePointer<CInt>>>)
    -> CInt {
  return p.value.value.pointee
}

@cxx @implementation
public func reseatNode(_ p: Ref<MutableCell<Node>>, _ to: Node) {
  p.value.value = to
}

// `__single` pointers.

@cxx @implementation
public func observeSingle(_ a: Ref<MutableCell<CInt>>,
                          _ b: Ref<MutableCell<CInt>>) -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

@cxx @implementation
public func readTwiceSingle(_ a: Ref<Cell<CInt>>,
                            _ b: Ref<MutableCell<CInt>>) -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

@cxx @implementation
public func bumpTrackedSingle(_ t: Ref<MutableCell<Tracked>>) {
  t.value.withUnsafeMutablePointer { $0.pointee.value += 1 }
}

@cxx @implementation
public func reseatSingle(
  _ p: Ref<MutableCell<UnsafeMutablePointer<CInt>?>>,
  _ to: UnsafeMutablePointer<CInt>?
) {
  p.value.value = to
}

// `__single` pointers that may be null.

@cxx @implementation
public func readNullableSingle(_ p: Ref<Cell<CInt>>?) -> CInt {
  guard let p else { return -1 }
  return p.value.value
}

@cxx @implementation
public func bumpNullableSingle(_ p: Ref<MutableCell<CInt>>?) {
  if let p { p.value.value += 1 }
}

// Methods, a namespace member and operators.

extension Counter {
  @cxx @implementation
  public static func reset(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = 0
  }

  @unsafe @cxx @implementation
  public func addTo(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += count
  }

  @unsafe @cxx @implementation
  public mutating func absorb(_ x: Ref<Cell<CInt>>) {
    count += x.value.value
  }

  @cxx @implementation
  public static func resetSingle(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = 0
  }

  @unsafe @cxx @implementation
  public func addToSingle(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += count
  }
}

extension ns {
  @cxx @implementation
  public static func increment(_ x: Ref<MutableCell<CInt>>) {
    x.value.value += 1
  }
}

extension Vector {
  @unsafe @cxx(`operator+=`) @implementation
  public mutating func add(_ rhs: Ref<Cell<Vector>>)
      -> UnsafeMutablePointer<Vector> {
    x += rhs.value.value.x
    y += rhs.value.value.y
    return withUnsafeMutablePointer(to: &self) { $0 }
  }
}

@cxx @implementation
public func == (a: Ref<Cell<Vector>>, b: Ref<Cell<Vector>>)
    -> Bool {
  return a.value.value.x == b.value.value.x &&
         a.value.value.y == b.value.value.y
}

// Overloads.

@cxx @implementation
public func pick(_ x: Ref<MutableCell<CInt>>) -> CInt {
  return x.value.value &* 10
}

@cxx @implementation
public func pick(_ x: UnsafeMutablePointer<CInt>) -> CInt {
  return x.pointee &* 100
}

@cxx @implementation
public func project(_ x: Ref<Cell<CInt>>) -> CInt {
  return x.value.value &+ 1
}

// A lifetimebound reference: the view points at the C++ referent.

@cxx @implementation
@_lifetime(borrow x)
public func viewInt(_ x: Ref<Cell<CInt>>) -> IntView {
  let p = x.value.withUnsafePointer { $0 }
  return _overrideLifetime(IntView(value: p), copying: x)
}
