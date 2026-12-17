// {"extraArgs":["-enable-experimental-feature","NewMoveChecker"],"kind":"emit-silgen","original":"944b6772","signature":"createInputFunctionArgument(swift::Lowering::SILGenBuilder&, swift::SILType, swift::SILLocation, swift::ValueDecl*, bool, swift::LifetimeAnnotation, bool, bool, bool)","signatureAssert":"Assertion failed: (value->getType().isObject()), function copyOwnedObjectRValue","signatureNext":"Lowering::SILGenBuilder::createInputFunctionArgument"}
// RUN: %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
@available(SwiftStdlib 5.9, *)
actor a<each b> {
  struct c {
    var d: ()
    var e: (repeat [each b]) {
      @storageRestrictions(initializes: d)
      init {
      }
      get {
      }
    }
  }
}
