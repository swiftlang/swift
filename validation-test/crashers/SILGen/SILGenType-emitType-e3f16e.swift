// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"(anonymous namespace)::SILGenType::emitType()","signatureAssert":"Assertion failed: (isa<ClassDecl>(theType) && \"destructor in a non-class, non-moveonly type\"), function visitDestructorDecl","signatureNext":"Lowering::SILGenModule::visitNominalTypeDecl"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public struct a {
  deinit {
  }
}
