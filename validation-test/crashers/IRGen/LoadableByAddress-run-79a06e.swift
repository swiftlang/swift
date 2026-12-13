// {"kind":"emit-irgen","signature":"(anonymous namespace)::LoadableByAddress::run()","signatureNext":"SILPassManager::runTransformBody"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
struct b {
  var c, d, e, f, g: Int
}
class h {
  var r = 1
}
enum i {
  case j(@convention(thin) (b) -> Int)
}
func k() -> [i] {
  let l: @convention(thin) (b) -> Int = {
    $0.g
  }
  return [
    .j(l)
  ]
}
func q(
  a: h
) -> (Int, () -> Void, () -> Int, (Int) -> Int) {
  let m =
    3
  let n: () -> Void = {
  }
  let o: () -> Int = {
    a.r
  }
  let p: (Int) -> Int = { s in
    s
  }
  return (m, n, o, p)
}
