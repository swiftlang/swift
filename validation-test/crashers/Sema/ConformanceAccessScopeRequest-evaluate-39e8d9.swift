// {"kind":"typecheck","signature":"swift::ConformanceAccessScopeRequest::evaluate(swift::Evaluator&, swift::DeclContext*, swift::ProtocolDecl*) const","signatureAssert":"Assertion failed: (scopeIntersection.has_value()), function evaluate","signatureNext":"SimpleRequest::evaluateRequest"}
// RUN: not --crash %target-swift-frontend -typecheck %s
enum E {
  private protocol P {
    func f()
  }
  protocol Q: P {
  }
}
enum F {
  private struct T: E.Q {
    func f() {
    }
  }
}
