protocol P {
  associatedtype A
  associatedtype B
  func f(_: A, _: B)
  func g(_: B)
}

struct S: P {
  func f(_: String, _: Float) {}                                 // (1)
  func g(_: Bool) {}
}

extension P {
  func f(_: Int, _: B) {}                                        // (2)
  func f(_: Void, _: Array<B>) {}                                // (3)
}
