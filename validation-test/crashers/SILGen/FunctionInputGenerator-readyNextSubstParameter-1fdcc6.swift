// {"kind":"emit-silgen","signature":"swift::Lowering::FunctionInputGenerator::readyNextSubstParameter()","signatureAssert":"Assertion failed: (N + M <= size() && \"Invalid specifier\"), function slice","signatureNext":"ArgumentInitHelper::makeArgument"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a {
  struct b<c> {
    func d<each e>(g: repeat each e) {
    }
  }
  let f = b<Int>.d<Int, String>
}
