import Foundation

@objc @implementation extension Counter {
  var value: CInt = 0

  override init() {
    super.init()
  }

  init(seed: borrowing MutableCell<CInt>) {
    seed.value = seed.value &+ 1
    value = seed.value &* 2
    super.init()
  }

  func addTwice(_ x: borrowing MutableCell<CInt>,
                y: borrowing MutableCell<CInt>) {
    x.value = x.value &+ y.value
    x.value = x.value &+ y.value
  }

  func copy(from src: borrowing Cell<CInt>,
            to dst: borrowing MutableCell<CInt>) {
    dst.value = dst.value &+ src.value
    dst.value = dst.value &+ src.value
  }

  func addValueTwice(_ x: borrowing MutableCell<CInt>) {
    x.value = x.value &+ value
    x.value = x.value &+ value
  }

  func movePoint(_ p: borrowing MutableCell<Vec2>, by delta: CInt) {
    p.value.x = p.value.x &+ delta
    p.value.y = p.value.y &+ p.value.x
  }

  func addTwiceChecked(_ x: borrowing MutableCell<CInt>,
                       y: borrowing MutableCell<CInt>) throws {
    if y.value < 0 {
      throw NSError(domain: "negative", code: 1)
    }
    x.value = x.value &+ y.value
    x.value = x.value &+ y.value
  }

  class func classAddTwice(_ x: borrowing MutableCell<CInt>,
                           y: borrowing MutableCell<CInt>) {
    x.value = x.value &+ y.value
    x.value = x.value &+ y.value
  }
}

@objc @implementation
func topAddTwice(_ x: borrowing MutableCell<CInt>,
                 _ y: borrowing MutableCell<CInt>) {
  x.value = x.value &+ y.value
  x.value = x.value &+ y.value
}

// Swift sees the header's declarations, with pointers.
@_cdecl("swiftCallers")
func swiftCallers() {
  let c = Counter()
  var a: CInt = 1
  var b: CInt = 1
  c.addTwice(&a, y: &b)
  print("Swift addTwice(&a, &b): \(a)")
  var v: CInt = 1
  withUnsafeMutablePointer(to: &v) { c.addTwice($0, y: $0) }
  print("Swift addTwice(p, p): \(v)")
  var seed: CInt = 4
  let seeded = Counter(seed: &seed)
  print("Swift Counter(seed: &seed): \(seeded.value), seed \(seed)")
}
