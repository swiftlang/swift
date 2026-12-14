// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-emit-module-path","/dev/null"],"kind":"emit-sil","original":"0d391cd5","signature":"swift::serialization::Serializer::DeclSerializer::visitSubscriptDecl(swift::SubscriptDecl const*)","signatureAssert":"Assertion failed: (llvm::isUInt<Width>(data) && \"data value does not fit in the given bit width\"), function assertValid","signatureNext":"Serializer::DeclSerializer::visit"}
// RUN: not --crash %target-swift-frontend -emit-sil -experimental-allow-module-with-compiler-errors -emit-module-path /dev/null %s
struct a {
  subscript() -> a {
    yielding borrow {
    }
    yielding mutate {
    }
    willSet {
    }
    didSet
  }
}
