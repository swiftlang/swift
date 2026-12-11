// {"extraArgs":["-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","original":"b811c10f","signature":"createInputFunctionArgument(swift::Lowering::SILGenBuilder&, swift::SILType, swift::SILLocation, swift::ValueDecl*, bool, swift::LifetimeAnnotation, bool, bool, bool)","signatureAssert":"Assertion failed: (value->getType().isAddress() && \"lvalues always have isAddress() type\"), function forLValue","signatureNext":"Lowering::SILGenBuilder::createInputFunctionArgument"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
class a<b> {
  var c: b
  var f = ""
  var d: b {
    @storageRestrictions(initializes: c, accesses: f)
    init {
    }
    get {
    }
  }
  init<e>() where e == b {
  }
}
