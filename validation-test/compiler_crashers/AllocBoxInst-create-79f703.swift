// {"kind":"emit-silgen","signature":"swift::AllocBoxInst::create(swift::SILDebugLocation, swift::CanTypeWrapper<swift::SILBoxType>, swift::SILFunction&, std::__1::optional<swift::SILDebugVariable>, swift::HasDynamicLifetime_t, bool, swift::UsesMoveableValueDebugInfo_t, swift::HasPointerEscape_t, bool)","signatureAssert":"Assertion failed: ((!Var || !Var->Loc || *Var->Loc == Loc.getLocation().strippedForDebugVariable()) && \"alloc_box variable location must match the instruction location\"), function create","signatureNext":"SILBuilder::createAllocBox"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a: ~Copyable {
}
enum b: ~Copyable {
  case c(a, Int, String)
}
func d(e: consuming b) -> Int {
  switch consume e {
  case .c(let f, var g, "") where g > 0:
    f
  case let h:
    return 0
  }
}
