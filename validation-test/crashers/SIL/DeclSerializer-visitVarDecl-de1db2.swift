// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-emit-module-path","/dev/null"],"kind":"emit-sil","original":"822cfcc1","signature":"swift::serialization::Serializer::DeclSerializer::visitVarDecl(swift::VarDecl const*)","signatureAssert":"Assertion failed: (llvm::isUInt<Width>(data) && \"data value does not fit in the given bit width\"), function assertValid","signatureNext":"Serializer::DeclSerializer::visit"}
// RUN: not --crash %target-swift-frontend -emit-sil -experimental-allow-module-with-compiler-errors -emit-module-path /dev/null %s
struct a {
  var b: a {
    yielding borrow {
    }
    yielding mutate {
    }
    willSet {
    }
    didSet
  }
}
