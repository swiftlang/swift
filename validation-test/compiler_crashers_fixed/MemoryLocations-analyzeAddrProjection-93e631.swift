// {"kind":"emit-sil","signature":"swift::MemoryLocations::analyzeAddrProjection(swift::SingleValueInstruction*, unsigned int, unsigned int, llvm::SmallVectorImpl<swift::SILValue>&, llvm::DenseMap<std::__1::pair<unsigned int, unsigned int>, unsigned int, llvm::DenseMapInfo<std::__1::pair<unsigned int, unsigned int>, void>, llvm::detail::DenseMapPair<std::__1::pair<unsigned int, unsigned int>, unsigned int>>&)","signatureAssert":"Assertion failed: (isa<InitEnumDataAddrInst>(projection) || isa<UncheckedEnumDataAddrInstBase>(projection) || isa<InitExistentialAddrInst>(projection)), function analyzeAddrProjection","signatureNext":"MemoryLocations::analyzeLocationUsesRecursively"}
// RUN: %target-swift-frontend -emit-sil %s -o /dev/null
class a {
  var b: Int
  init(b: Int) {
    self.b = b
  }
}
struct c<d> {
  var e: d
  var r: a
}
struct f<d> {
  var g: c<d>
  var s: c<d> {
    borrow {
      g
    }
  }
  var h: d {
    borrow {
      g.e
    }
  }
}
enum i<p> {
  case j(p, a)
  case t(p)
  case k
  func l(u: (p, a?) -> Int) -> Int {
    switch self {
    case .j(let m, let r):
      return u(m, r)
    case .t(let m):
      return u(m, nil)
    case .k:
      return 0
    }
  }
}
func n<q: Equatable>(
  v: i<f<q>>, o: q
) {
  v.l { w, x in
    w.h == o ? 0 : w.s.r.b
  }
}
