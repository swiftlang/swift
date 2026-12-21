protocol DerivedTwo: Base where A == Array<Int>, B == Array<Bool> {}

func algorithmSeven<T: DerivedTwo>(_: T) where T.A == T.B {}
// error: no type for `T.A' can satisfy both `T.A == Array<Bool>'
// and `T.A == Array<Int>'
