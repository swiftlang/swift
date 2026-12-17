// {"kind":"typecheck","signature":"swift::DerivedConformance::deriveDifferentiable(swift::AssociatedTypeDecl*)","signatureNext":"AssociatedTypeInference::solve"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
import _Differentiation
@propertyWrapper struct a {
  var wrappedValue: <#type#> {
    struct b: Differentiable {
      @a var c: <#type#>
    }
  }
}
