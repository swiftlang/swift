// RUN: %target-swift-frontend -O -emit-sil %s -o /dev/null
// RUN: %target-swift-frontend -O -emit-ir %s -o /dev/null

// PackTypeElimination clones an open_pack_element whose substitutions
// reference an eliminated pack element archetype. The users of the
// environment opened by the original open_pack_element must be cloned too.

public protocol IntoTuple {
  func asTuple<each E>() -> (repeat each E)
  func asTuples<each E>() -> (repeat each E)
}

public struct Arr<Element> {
  var storage: [Element]
  public init(_ s: [Element]) { storage = s }
}

extension Arr: IntoTuple {
  public func asTuple<each E>() -> (repeat each E) {
    var indices = storage.indices.makeIterator()
    return (repeat storage[indices.next()!] as! each E)
  }

  public func asTuples<each E>() -> (repeat each E) where Element: IntoTuple {
    var indices = storage.indices.makeIterator()
    return (repeat storage[indices.next()!].asTuple() as each E)
  }

  public func asTuples<each E>() -> (repeat each E) {
    return self.asTuple()
  }
}

public func test() -> ((Float, Float), (Float, Float)) {
  let inner = Arr<Double>([1.0, 2.0])
  return Arr([inner, inner]).asTuples()
}
