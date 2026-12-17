// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"0d391cd5","signature":"swift::serialization::Serializer::DeclSerializer::visitSubscriptDecl(swift::SubscriptDecl const*)","signatureAssert":"Assertion failed: (llvm::isUInt<Width>(data) && \"data value does not fit in the given bit width\"), function assertValid","signatureNext":"Serializer::DeclSerializer::visit"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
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
