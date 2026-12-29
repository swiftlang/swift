#if IncludeNewProtos
@reparentable
public protocol Elements: ~Copyable {
  associatedtype Element: ~Copyable
}

@reparentable
public protocol Consuming: Elements, ~Copyable {
  @_nonoverride associatedtype Element: ~Copyable
  init(consuming: consuming Self.Element)
}

public protocol Legacy: Consuming {
  @_nonoverride associatedtype Element: Copyable
  init(legacy: Element)
}

// Implies 'Legacy: @reparented Elements'.
extension Legacy: @reparented Consuming { }

extension Consuming where Self: Legacy {
  public init(consuming e: consuming Element) { self.init(legacy: e) }
}

@inline(never)
func viaConsuming<T: Consuming & ~Copyable>(
  _: T.Type, _ e: consuming T.Element
) -> T {
  T(consuming: e)
}

@inline(never)
func elementName<T: Elements & ~Copyable>(_: T.Type) -> String {
  "\(T.Element.self)"
}

// Reaches 'Elements' through the base protocol witness table of the
// reparented 'Legacy: Consuming' conformance.
@inline(never)
func elementNameViaConsuming<T: Consuming & ~Copyable>(_ t: T.Type) -> String {
  elementName(t)
}

public func libraryFunc<T: Legacy>(_ t: T.Type, _ e: T.Element) {
  print("new library")
  print(viaConsuming(t, e))
  print(elementName(t))
  print(elementNameViaConsuming(t))
}
#else
public protocol Legacy {
  associatedtype Element
  init(legacy: Element)
}

public func libraryFunc<T: Legacy>(_ t: T.Type, _ e: T.Element) {
  print("old library")
}
#endif
