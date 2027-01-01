// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::prepareAccessorBaseArg(swift::SILLocation, swift::Lowering::ManagedValue, swift::CanType, swift::SILDeclRef)","signatureNext":"Lowering::SILGenFunction::prepareAccessorBaseArgForFormalAccess"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a<each b> = (repeat each b)
protocol c {
}
extension a: c where repeat each b: c {
  var d: () {
    d
  }
}
