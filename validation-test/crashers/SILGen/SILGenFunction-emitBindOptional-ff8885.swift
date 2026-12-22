// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitBindOptional(swift::SILLocation, swift::Lowering::ManagedValue, unsigned int)","signatureAssert":"Assertion failed: (optValue.isPlusOne(*this) && \"Can only bind plus one values\"), function emitBindOptional","signatureNext":"RValueEmitter::visitBindOptionalExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a<b, c> {
  subscript<d>(e: d) -> c? {
  }
}
@available(SwiftStdlib 6.2, *)
class f<let g: Int>: a<InlineArray<g, Float>, (Double, InlineArray<g, Float>)> {
}
@available(SwiftStdlib 6.2, *)
func h<let i: Int>(
  j: f<i>
) {
  let k = j[0]
  k?.0
}
