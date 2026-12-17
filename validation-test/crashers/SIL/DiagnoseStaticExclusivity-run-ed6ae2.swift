// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-sil","signature":"(anonymous namespace)::DiagnoseStaticExclusivity::run()","signatureAssert":"Assertion failed: (Storage && \"unidentified formal access\"), function checkForViolationsAtInstruction","signatureNext":"SILPassManager::runTransformBody"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
struct a<b: ~Copyable>: ~Copyable {
  var c: b
}
func d() -> Builtin.RawPointer {
}
func e<b: ~Copyable>(_: b.Type) {
  switch (Builtin.borrowAt(d()) as a<b>).c {
  case _:
    break
  }
}
