// {"kind":"complete","original":"05bbfa46","signature":"swift::SynthesizeAccessorRequest::evaluate(swift::Evaluator&, swift::AbstractStorageDecl*, swift::AccessorKind) const","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"SynthesizeAccessorRequest::OutputType"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a {
  associatedtype b
  subscript(: String) -> b
  class c: a {
    #^^#    lazy subscript(: String) -> c
  }
}
