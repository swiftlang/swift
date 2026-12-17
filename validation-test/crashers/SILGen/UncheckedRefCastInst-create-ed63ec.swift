// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::UncheckedRefCastInst::create(swift::SILDebugLocation, swift::SILValue, swift::SILType, swift::SILFunction&, swift::ValueOwnershipKind)","signatureAssert":"Assertion failed: (Operand->getType().getCategory() == SILValueCategory::Object), function create","signatureNext":"Lowering::SILGenBuilder::createUncheckedRefCast"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
open class d {
  public init() {
  }
  open func f() -> (Any, Self) {
    fatalError()
  }
}
open class g: d {
}
@inlinable public func l() {
  _ = g().f()
}
