// {"kind":"emit-irgen","signature":"swift::irgen::IRGenFunction::getDynamicSelfMetadata()","signatureAssert":"Assertion failed: (SelfValue && \"no local self metadata\"), function getDynamicSelfMetadata","signatureNext":"emitDirectTypeMetadataRef"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
struct a<b>: ~Copyable {
  deinit {}
}
class c {
  func d() -> () -> Void {
    var e = a<Self>()
    return { e = a() }
  }
}
