// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitManagedCopy(swift::SILLocation, swift::SILValue, swift::Lowering::TypeLowering const&)","signatureAssert":"Assertion failed: (lowering.getLoweredType() == v->getType()), function emitManagedCopy","signatureNext":"createInputFunctionArgument"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
}
extension Int: a {
}
protocol b {
  associatedtype c
  func d() -> c
}
struct e: b {
  func d() -> some a {
    2
  }
}
struct f<g> where g == e.c {
}
func h(
  i: f<e.c>
) {
}
