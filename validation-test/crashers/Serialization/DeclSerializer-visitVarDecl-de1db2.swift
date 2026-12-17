// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"822cfcc1","signature":"swift::serialization::Serializer::DeclSerializer::visitVarDecl(swift::VarDecl const*)","signatureAssert":"Assertion failed: (llvm::isUInt<Width>(data) && \"data value does not fit in the given bit width\"), function assertValid","signatureNext":"Serializer::DeclSerializer::visit"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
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
