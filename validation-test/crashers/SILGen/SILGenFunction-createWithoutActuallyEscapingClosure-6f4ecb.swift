// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::createWithoutActuallyEscapingClosure(swift::SILLocation, swift::Lowering::ManagedValue, swift::SILType)","signatureAssert":"Assertion failed: (thunk->isWithoutActuallyEscapingThunk()), function createWithoutActuallyEscapingClosure","signatureNext":"RValueEmitter::visitMakeTemporarilyEscapableExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
// REQUIRES: OS=macosx
enum a<b>: ~Copyable {
  case c(() -> b)
}
protocol d<e, f> {
  associatedtype e
  associatedtype f
  func g(_: e) -> a<f>
}
func h(
  i: d<Int, Int>,
  j: Int
) {
  switch i.g(j) {
  case .c(let k):
    withoutActuallyEscaping(k) { l in
    }
  }
}
