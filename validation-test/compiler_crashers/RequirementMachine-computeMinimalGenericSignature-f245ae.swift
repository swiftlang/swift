// {"kind":"emit-silgen","signature":"swift::rewriting::RequirementMachine::computeMinimalGenericSignature(bool)","signatureAssert":"Assertion failed: (!Params.empty() && \"Not a from-source top-level generic signature rewrite system\"), function computeMinimalGenericSignature","signatureNext":"AbstractGenericSignatureRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b, c> {
}
class d<e> {
  func f(l: @escaping @Sendable (d) -> Void) {
  }
}
class g<h: Sendable, i>: d<h> {
  override func f(l: @escaping @Sendable (g) -> Void) {
  }
}
func j(handler: g<a<Int, String>, String>) {
  handler.f { k in
  }
}
