struct Triple<X, Y, Z> {}

extension Triple where X == Array<Y>, X == Array<Z> {
  func f(x: Y) -> Z {
    return x  // okay!
  }
}
