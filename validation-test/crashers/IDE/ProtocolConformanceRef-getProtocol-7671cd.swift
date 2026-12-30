// {"kind":"complete","original":"c4eebf7a","signature":"swift::ProtocolConformanceRef::getProtocol() const","signatureAssert":"Assertion failed: (isAbstract()), function getAbstract","signatureNext":"Mangle::ASTMangler::appendAnyProtocolConformance"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a {
  associatedtype b
}
extension Array: Comparable where Element: Comparable
  struct c<d: Comparable {
    e = h(f: #^^#
    func h<g>(f: c<[g.b]>) where g: a
