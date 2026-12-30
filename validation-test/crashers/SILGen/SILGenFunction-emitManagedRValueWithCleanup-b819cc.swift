// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitManagedRValueWithCleanup(swift::SILValue, swift::Lowering::TypeLowering const&)","signatureAssert":"Assertion failed: (lowering.getLoweredType().getObjectType() == v->getType().getObjectType()), function emitManagedRValueWithCleanup","signatureNext":"Lowering::SILGenFunction::emitApply"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
public protocol a {
}
extension Int: a {
}
class c {
}
public func d(_: Bool) -> (a, some AnyObject, Int) {
  (1, c(), 2)
}
@inlinable func e(b: Bool) {
  if b {
    d(false)
  }
}
