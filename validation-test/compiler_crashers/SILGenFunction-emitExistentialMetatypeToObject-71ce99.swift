// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitExistentialMetatypeToObject(swift::SILLocation, swift::Lowering::ManagedValue, swift::SILType)","signatureAssert":"Assertion failed: (!hasCleanup()), function getUnmanagedValue","signatureNext":"RValueEmitter::visitExistentialMetatypeToObjectExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
// REQUIRES: OS=macosx
func a(b: borrowing AnyObject.Type) -> [AnyObject] {
  [b]
}
