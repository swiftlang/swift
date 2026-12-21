// {"kind":"emit-sil","signature":"swift::TypeTreeLeafTypeRange::constructFilteredProjections(swift::SILValue, swift::SILInstruction*, llvm::SmallBitVector&, swift::DominanceInfo*, llvm::function_ref<bool (swift::SILValue, swift::TypeTreeLeafTypeRange, swift::NeedsDestroy_t)>)","signatureAssert":"Assertion failed: (foundProjection || llvm::count_if( enumDecl->getAllElements(), [](auto *elt) { return elt->hasAssociatedValues(); }) == 1 || isDominatedByPayloadlessSwitchEnumAddrDests(insertPt, seais, domTree)), function constructFilteredProjections","signatureNext":"TypeTreeLeafTypeRange::constructProjectionsForNeededElements"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
struct a {
  init(_: Int) {
  }
}
enum b: ~Copyable {
  case c(a, Int, Bool)
  case h(Any)
  case d
  case e
}
func f(d: Bool) {
  let g: b = d ? .c(a(9), 1, true) : .e
  switch g {
  case .c:
    0
  case .h:
    0
  case .d:
    0
  case .e:
    0
  }
}
