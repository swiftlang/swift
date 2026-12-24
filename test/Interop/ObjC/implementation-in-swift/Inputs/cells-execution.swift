import Foundation

@objc @implementation extension Counter {
  var value: CInt = 0

  override init() {
    super.init()
  }

  init(seed: Ref<MutableCell<CInt>>) {
    seed.value.value = seed.value.value &+ 1
    value = seed.value.value &* 2
    super.init()
  }

  func addTwice(_ x: Ref<MutableCell<CInt>>, y: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ y.value.value
    x.value.value = x.value.value &+ y.value.value
  }

  func copy(from src: Ref<Cell<CInt>>, to dst: Ref<MutableCell<CInt>>) {
    dst.value.value = dst.value.value &+ src.value.value
    dst.value.value = dst.value.value &+ src.value.value
  }

  func addValueTwice(_ x: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ value
    x.value.value = x.value.value &+ value
  }

  func movePoint(_ p: Ref<MutableCell<Vec2>>, by delta: CInt) {
    p.value.value.x = p.value.value.x &+ delta
    p.value.value.y = p.value.value.y &+ p.value.value.x
  }

  func readNullable(_ p: Ref<Cell<CInt>>?) -> CInt {
    guard let p else { return -1 }
    return p.value.value
  }

  func bumpNullable(_ p: Ref<MutableCell<CInt>>?) {
    if let p { p.value.value += 1 }
  }

  func addTwiceChecked(_ x: Ref<MutableCell<CInt>>,
                       y: Ref<MutableCell<CInt>>) throws {
    if y.value.value < 0 {
      throw NSError(domain: "negative", code: 1)
    }
    x.value.value = x.value.value &+ y.value.value
    x.value.value = x.value.value &+ y.value.value
  }

  class func classAddTwice(_ x: Ref<MutableCell<CInt>>,
                           y: Ref<MutableCell<CInt>>) {
    x.value.value = x.value.value &+ y.value.value
    x.value.value = x.value.value &+ y.value.value
  }
}

@objc @implementation
func topAddTwice(_ x: Ref<MutableCell<CInt>>, _ y: Ref<MutableCell<CInt>>) {
  x.value.value = x.value.value &+ y.value.value
  x.value.value = x.value.value &+ y.value.value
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
  print("Swift readNullable(nil): \(c.readNullable(nil))")
}
