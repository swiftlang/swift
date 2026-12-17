import CCells

// Aliasing pointers and storage the body reaches otherwise.

@c @implementation
public func observe(_ a: Ref<MutableCell<CInt>>,
                    _ b: Ref<MutableCell<CInt>>) -> CInt {
  a.value.value = 1
  b.value.value = 2
  return a.value.value
}

@c @implementation
public func readTwice(_ a: Ref<Cell<CInt>>,
                      _ b: Ref<MutableCell<CInt>>) -> CInt {
  let x = a.value.value
  b.value.value = x &+ 99
  return a.value.value &+ x
}

@c @implementation
public func observeGlobal(_ x: Ref<MutableCell<CInt>>) -> CInt {
  global = 5
  x.value.value = 7
  return global
}

@c @implementation
public func readGlobal(_ x: Ref<Cell<CInt>>) -> CInt {
  let before = x.value.value
  global = before &+ 1
  return x.value.value
}

@c @implementation
public func readAroundCallback(_ x: Ref<Cell<CInt>>) -> CInt {
  let before = x.value.value
  bump()
  return x.value.value &- before
}

@c @implementation
public func writeAroundCallback(_ x: Ref<MutableCell<CInt>>) -> CInt {
  x.value.value = 10
  bump()
  return x.value.value
}

// A struct and a pointer slot.

@c @implementation
public func moveBy(_ p: Ref<MutableCell<Point>>, _ dx: CInt, _ dy: CInt) {
  p.value.value = Point(x: p.value.value.x &+ dx, y: p.value.value.y &+ dy)
}

@c @implementation
public func reseat(_ p: Ref<MutableCell<UnsafeMutablePointer<CInt>?>>,
                   _ to: UnsafeMutablePointer<CInt>?) {
  p.value.value = to
}

// `__single` pointers that may be null.

@c @implementation
public func readNullable(_ p: Ref<Cell<CInt>>?) -> CInt {
  guard let p else { return -1 }
  return p.value.value
}

@c @implementation
public func bumpNullable(_ p: Ref<MutableCell<CInt>>?) {
  if let p { p.value.value += 1 }
}

// An implementation without a cell.

@c @implementation
public func fill(_ p: UnsafeMutablePointer<CInt>, _ n: CInt, _ value: CInt) {
  for i in 0..<Int(n) {
    p[i] = value
  }
}
