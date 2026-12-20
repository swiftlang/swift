// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"865de0bf","signature":"swift::IsImplicitlyUnwrappedOptionalRequest::evaluate(swift::Evaluator&, swift::ValueDecl*) const","signatureAssert":"Assertion failed: (Index < this->size() && \"Invalid index!\"), function operator[]","signatureNext":"IsImplicitlyUnwrappedOptionalRequest::OutputType"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
{
  protocol a {
    associatedtype b
    var c: b
  }
  class d: a {
    var c: d {
      didSet;
    }
  }
  e
}
