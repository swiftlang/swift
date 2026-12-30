// {"extraArgs":["-enable-experimental-feature","NewMoveChecker"],"kind":"emit-silgen","original":"be7de95f","signature":"getBaseAccessKind(swift::Lowering::SILGenModule&, swift::AbstractStorageDecl*, swift::Lowering::SGFAccessKind, swift::AccessStrategy, swift::CanType, bool)","signatureAssert":"Assertion failed: (accessKind == SGFAccessKind::ReadWrite), function getBaseAccessKind","signatureNext":"SILGenLValue::visitMemberRefExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
struct a {
  var b: () {
    get {
    }
    set {
      consume b
    }
  }
}
