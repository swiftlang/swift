// {"extraArgs":["-O"],"kind":"emit-irgen","original":"bedbd827","signature":"swift::irgen::LocalTypeDataCache::tryGet(swift::irgen::IRGenFunction&, swift::irgen::LocalTypeDataKey, bool, swift::irgen::DynamicMetadataRequest)","signatureNext":"IRGenFunction::tryGetLocalTypeMetadata"}
// RUN: %target-swift-frontend -emit-irgen -o /dev/null -O %s
// REQUIRES: OS=macosx
public protocol a: RandomAccessCollection {
  typealias b = Element
}
public class c<e> {
  var v: e
  init(v: e) {
    self.v = v
  }
}
public class d<g: a>: c<g.b> {
  let w: g
  init(w: g, f: g.Element) {
    self.w = w
    super.init(v: f)
  }
}
struct h<e> {
  var i: Int
  var j: e
  func k() -> e {
    j
  }
}
struct l<e> {
  let n: e
  init(_ n: e) {
    self.n = n
  }
}
@available(SwiftStdlib 5.9, *)
struct m<each e> {
  var x: (repeat l<each e>)
  init(_ o: repeat each e) {
    x = (repeat l(each o))
  }
}
enum p {
  static let t = TaskLocal(wrappedValue: 0)
}
@available(SwiftStdlib 5.9, *)
public actor q<each e> {
  var r: m<repeat each e>
  var y: h<Int>
  init(o: repeat each e) {
    r = m(repeat each o)
    y = h(i: 1, j: 2)
  }
  public func u<g>(
    s: d<g>
  ) async throws {
    try await p.t.withValue(y.k()) {
      try await withThrowingTaskGroup(of: g.b.self) { z in
        for aa in s.w.indices {
          z.addTask {
            try await withCheckedThrowingContinuation { ab in
              aa
            }
          }
        }
        var ac: [g.b] = []
        for try await ad in z {
          ac.append(ad)
          self
        }
      }
    }
  }
}
