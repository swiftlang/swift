// {"kind":"typecheck","original":"2e66ebec","signature":"swift::deriveImplicitSendableConformance(swift::Evaluator&, swift::NominalTypeDecl*)","signatureAssert":"Assertion failed: (!type->hasTypeParameter() && \"no generic environment provided for type with type parameters\"), function mapTypeIntoEnvironment","signatureNext":"ImplicitKnownProtocolConformanceRequest::OutputType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  struct b<c> {
    class d {
      extension <#type#> {
        class e: d {
        }
      }
    }
  }
}
