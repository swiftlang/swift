// {"kind":"typecheck","original":"932e2d75","signature":"swift::constraints::TypeVarBindingProducer::computeNext()","signatureAssert":"Assertion failed: (!type->hasError()), function computeNext","signatureNext":"TypeVarBindingProducer"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
    struct c: a
  {
    class d<e
      class f<g: a>: d<g.b>
        func h {
          \f<c>.x
