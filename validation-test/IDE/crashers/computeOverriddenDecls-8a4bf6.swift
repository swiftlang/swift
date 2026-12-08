// {"kind":"complete","original":"25d7e66e","signature":"computeOverriddenDecls(swift::ValueDecl*, bool)","signatureAssert":"Assertion failed: ((Current == End || Op(*Current)) && \"Not primed!\"), function OptionalTransformIterator","signatureNext":"OverriddenDeclsRequest::evaluate"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a {
  associatedtype b
  @differentiable func c(d: b
  protocol e: a {
    @differentiable    c(  d: #^^#
