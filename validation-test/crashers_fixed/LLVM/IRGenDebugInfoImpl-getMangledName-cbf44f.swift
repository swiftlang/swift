// {"extraArgs":["-O","-g","-enable-library-evolution"],"kind":"emit-ir","original":"f0302baa","signature":"(anonymous namespace)::IRGenDebugInfoImpl::getMangledName(swift::irgen::DebugTypeInfo)","signatureNext":"IRGenDebugInfoImpl::getOrCreateType"}
// RUN: %target-swift-frontend -emit-ir -O -g -enable-library-evolution %s -o /dev/null
public protocol a {
  associatedtype b: Sequence
  associatedtype c: AsyncSequence where c.Element == b.Element
  func d(e: b) -> c
  func f()
}
public struct k<g>: AsyncSequence, AsyncIteratorProtocol {
  var count: Int
  public func next() -> g? {
    nil
  }
  public func makeAsyncIterator() -> Self {
    self
  }
}
public struct h<i>: a {
  public func d(e j: [i]) -> k<i> {
    k(count: j.count)
  }
  public func f() {
  }
}
