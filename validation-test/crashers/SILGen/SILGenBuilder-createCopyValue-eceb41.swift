// {"extraArgs":["-enable-library-evolution","-enable-experimental-feature","Lifetimes"],"kind":"emit-silgen","original":"30e1e8d4","signature":"swift::Lowering::SILGenBuilder::createCopyValue(swift::SILLocation, swift::Lowering::ManagedValue, swift::Lowering::TypeLowering const&)","signatureNext":"ArgumentInitHelper::emitParam"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
public struct a: ~Escapable {
  @inlinable borrowing func b() {
  }
}
func d(c: borrowing a) {
}
