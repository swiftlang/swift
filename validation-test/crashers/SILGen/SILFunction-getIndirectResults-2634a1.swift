// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","original":"49283696","signature":"swift::SILFunction::getIndirectResults() const","signatureAssert":"Assertion failed: (N + M <= size() && \"Invalid specifier\"), function slice","signatureNext":"Lowering::SILGenFunction::prepareIndirectResultInit"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
func a<b>(c: b = 0 > b)
