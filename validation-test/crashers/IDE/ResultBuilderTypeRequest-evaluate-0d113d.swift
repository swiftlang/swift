// {"kind":"complete","original":"6621ccc8","signature":"swift::ResultBuilderTypeRequest::evaluate(swift::Evaluator&, swift::ValueDecl*) const","signatureAssert":"Assertion failed: (ctx.Diags.hadAnyError()), function evaluate","signatureNext":"ResultBuilderTypeRequest::OutputType","useSourceOrderCompletion":true}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-order-completion -source-filename %s
#^^#@propertyWrapper @resultBuilder struct a<b{
wrappedValue: b typealias c<d> = a<d> typealias e = c struct f {
@e g = ""
#^h^#
