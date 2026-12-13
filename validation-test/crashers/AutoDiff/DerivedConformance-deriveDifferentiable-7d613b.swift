// {"kind":"complete","original":"4e1b673b","signature":"swift::DerivedConformance::deriveDifferentiable(swift::AssociatedTypeDecl*)","signatureAssert":"Assertion failed: (loc.isValid() && \"Expected valid source location\"), function checkAndDiagnoseImplicitNoDerivative","signatureNext":"AssociatedTypeInference::solve"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
protocol a: Differentiable {
  struct b: a {
    #^^#    lazy var c = {
    }
  }
}
