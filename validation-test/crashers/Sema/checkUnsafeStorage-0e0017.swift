// {"kind":"typecheck","original":"0b268d0e","signature":"swift::checkUnsafeStorage(swift::NominalTypeDecl*)","signatureAssert":"Assertion failed: (!type->hasTypeParameter() && \"no generic environment provided for type with type parameters\"), function mapTypeIntoEnvironment","signatureNext":"DeclChecker::visit"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  struct b<c> {
    class d: Sendable {
      extension <#type#> {
        class e: d {
        }
      }
    }
  }
}
