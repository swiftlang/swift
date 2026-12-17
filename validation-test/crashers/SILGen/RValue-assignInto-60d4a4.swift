// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","original":"ccb6e5d0","signature":"swift::Lowering::RValue::assignInto(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::SILValue) &&","signatureAssert":"Assertion failed: (tuple.getType() == destAddr->getType().getObjectType() && \"assigned tuple doesn't match the type of its destination\"), function assignInto","signatureNext":"Lowering::TranslationPathComponent::set"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
struct a {
}
protocol b {
  associatedtype c where c == a
}
class d<e> {
}
class f: d<(Int, () -> a?)> {
}
struct g<h: d<(Int, () -> a?)>> {
  var l: h
}
func i<j: b>(m: g<f>, k: j, n: ReferenceWritableKeyPath<f, (Int, () -> j.c)>) {
  m.l[keyPath: n].0 = 1
}
