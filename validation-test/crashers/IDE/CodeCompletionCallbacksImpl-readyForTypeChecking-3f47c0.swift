// {"kind":"complete","original":"51ef497b","signature":"(anonymous namespace)::CodeCompletionCallbacksImpl::readyForTypeChecking(swift::SourceFile*)","signatureAssert":"Assertion failed: (!HasOriginalArgs && \"Query original args instead\"), function getFirstTrailingClosureIndex","signatureNext":"Parser::performIDEInspectionSecondPassImpl"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a<b, c{
associatedtype b
associatedtype c
}
struct d<e{
f: e
}
struct g<e>: a {
typealias b = e
typealias c = e
h: e-> a
class i<j, k {
init(
(()) -> a<(j, k), (j, k)> = { l in
g<(j, k)> { m in
d {}#^^#
