protocol Indexable {
  associatedtype Index: Equatable
}

func algorithmFour<I: Indexable>(_: I) where I.Index: Comparable {...}
