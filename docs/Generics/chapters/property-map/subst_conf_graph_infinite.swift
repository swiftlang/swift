struct G<T>: N {
  typealias A = G<G<T>>
}

func f2<T: N>(_: T) where T.A == G<Int> {}  // error
