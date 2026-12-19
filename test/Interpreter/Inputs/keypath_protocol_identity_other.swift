public protocol OtherBase {
  var padding: Int { get }
  var base: Int { get set }
}

public protocol OtherDerived: OtherBase {
  var derived: Int { get set }
}

public func otherBasePath<T: OtherBase>(_: T.Type) -> WritableKeyPath<T, Int> {
  \T.base
}

public func otherDerivedBasePath<T: OtherDerived>(_: T.Type) -> WritableKeyPath<T, Int> {
  \T.base
}
