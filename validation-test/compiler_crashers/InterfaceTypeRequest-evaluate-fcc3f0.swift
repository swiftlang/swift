// {"kind":"typecheck","original":"6ed013c3","signature":"swift::InterfaceTypeRequest::evaluate(swift::Evaluator&, swift::ValueDecl*) const","signatureAssert":"Assertion failed: (!type->hasTypeParameter() && \"no generic environment provided for type with type parameters\"), function mapTypeIntoEnvironment","signatureNext":"ValueDecl::getInterfaceType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  class b<c> {
    extension b {
      struct d {
        e throws(c
      }
    }
  }
}
