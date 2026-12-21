// {"kind":"emit-silgen","signature":"swift::SILBuilder::insertImpl(swift::SILInstruction*)","signatureAssert":"Assertion failed: (hasValidInsertionPoint()), function insertImpl","signatureNext":"SILBuilder::createDeallocStack"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
enum a {
}
struct b: ~Copyable {
  var c: a
  deinit {
    switch c {
    }
  }
}
