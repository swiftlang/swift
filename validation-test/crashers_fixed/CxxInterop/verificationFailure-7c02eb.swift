// {"extraArgs":["-O","-cxx-interoperability-mode=default","-emit-clang-header-min-access","internal"],"kind":"emit-sil","original":"08432349","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitUncheckedEnumDataInst"}
// RUN: %target-swift-frontend -emit-sil -O -cxx-interoperability-mode=default -emit-clang-header-min-access internal %s
protocol a<b> {
  associatedtype b
  func d() -> b
}
struct e<f>: a {
  let aa: f
  func d() -> f {
    aa
  }
}
class g: a {
  func d() -> Int {
    2
  }
}
struct h<i> {
}
enum k<j, l>: ~Copyable {
  case ab(j)
  case ac
  case m(() -> a<j>)
}
func n<ad>(_ o: ad) -> a<ad> {
  e(aa: o)
}
func ae() -> a<Int> {
  g()
}
func q<ad>(_ r: () -> a<ad>) -> ad {
  let p = r()
  return p.d()
}
func s() -> Int {
  let t: () -> a<Int> = {
    n(7)
  }
  let c = q(t)
  return c
}
func af(u: Int) -> Bool {
  u > 0
}
func ag(u: Int) -> Int {
  1
}
func v<j>(
  _ ah: borrowing k<j, h<j>>,
  w: (j) -> Bool,
  x: (j) -> j
) -> j? {
  switch ah {
  case .ac:
    return nil
  case .ab(let ai):
    return ai
  case .m(let aj):
    let ak = aj().d()
    return ak
  }
}
func y<j>(
  _ ah: borrowing k<j, h<j>>,
  w: (j) -> Bool,
  x: (j) -> j
) {
  v(ah, w: w, x: x)
}
func al() -> Int {
  let z: k<Int, h<Int>> = .m(ae)
  y(z, w: af, x: ag)
  return s()
}
