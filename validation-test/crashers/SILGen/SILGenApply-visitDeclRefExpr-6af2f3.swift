// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","original":"973589f6","signature":"(anonymous namespace)::SILGenApply::visitDeclRefExpr(swift::DeclRefExpr*)","signatureAssert":"Assertion failed: (!afd->hasBackDeployedAttr() && \"cannot back deploy dynamically dispatched methods\"), function processClassMethod","signatureNext":"Lowering::CallEmission::forApplyExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
// REQUIRES: OS=macosx
open class a {
  @backDeployed(before: macOS 10.52) public func b() {
    b
  }
}
