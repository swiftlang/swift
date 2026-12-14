// {"kind":"complete","original":"743ac448","signature":"swift::GenericSignatureImpl::getSuperclassBound(swift::Type) const","signatureNext":"ConcreteContraction::performConcreteContraction"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
class a: b
  protocol b {
    associatedtype c where c: b, c: a
    extension #^^#
