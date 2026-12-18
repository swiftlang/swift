// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-sil","signature":"(anonymous namespace)::GatherUsesVisitor::checkForExclusivityHazards(swift::LoadInst*)","signatureAssert":"Assertion failed: (accessPath.isValid() && \"Invalid access path?!\"), function checkForExclusivityHazards","signatureNext":"GatherUsesVisitor::visitUse"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
struct a: ~Copyable {
}
struct b: ~Copyable {
  var c: Any
  var d: a
}
func e() -> Builtin.RawPointer {
  guard case borrowing f = Builtin.borrowAt(e()) as b else {
  }
  f.d
}
