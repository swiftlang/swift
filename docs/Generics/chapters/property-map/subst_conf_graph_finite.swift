struct H<T: N>: N {
  typealias A = T
}

func f2<T: N>(_: T) where T.A == H<H<Toe>> {}  // okay
