// {"kind":"emit-silgen","signature":"swift::SILBuilder::insertImpl(swift::SILInstruction*)","signatureAssert":"Assertion failed: (hasValidInsertionPoint()), function insertImpl","signatureNext":"Lowering::SILGenFunction::emitMoveOnlyMemberDestruction"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
enum a {
}
struct b: ~Copyable {
}
struct c: ~Copyable {
  var d: b
  var e: a
  deinit {
    switch e {
    }
  }
}
