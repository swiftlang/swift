// {"kind":"emit-silgen","original":"96f47d15","signature":"swift::Lowering::RValue::getAll(llvm::SmallVectorImpl<swift::Lowering::ManagedValue>&) &&","signatureAssert":"Assertion failed: (isComplete() && \"rvalue is not complete\"), function getAll","signatureNext":"Transform::transform"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a {
}
struct b {
}
typealias c = (b, (a, () -> Int))
func d<e>(_: inout e, _: e) {
}
func f(h: inout c, g: c) {
  d(&h, g)
}
