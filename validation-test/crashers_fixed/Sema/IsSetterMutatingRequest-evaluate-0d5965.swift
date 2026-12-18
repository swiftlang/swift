// {"kind":"typecheck","signature":"swift::IsSetterMutatingRequest::evaluate(swift::Evaluator&, swift::AbstractStorageDecl*) const","signatureNext":"IsSetterMutatingRequest::OutputType"}
// RUN: not %target-swift-frontend -typecheck %s
@abi(var a) var a {
  _modify
}
