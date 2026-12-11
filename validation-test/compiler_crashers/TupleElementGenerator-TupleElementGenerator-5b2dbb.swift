// {"kind":"emit-silgen","signature":"swift::Lowering::TupleElementGenerator::TupleElementGenerator(swift::Lowering::AbstractionPattern, swift::CanType)","signatureAssert":"Assertion failed: (origTupleType.matchesTuple(substType)), function TupleElementGenerator","signatureNext":"Lowering::AbstractionPattern::forEachTupleElement"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
@available(SwiftStdlib 6.0, *)
struct a<each b> {
  init(c: repeat each b) {
  }
  func h<each d>(e: repeat each d, g: (repeat each b) = (repeat Optional<each b>.none)) {
  }
}
@available(SwiftStdlib 6.0, *)
func f() {
  a().h()
}
