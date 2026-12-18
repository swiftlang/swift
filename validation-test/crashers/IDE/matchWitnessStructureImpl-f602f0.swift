// {"kind":"complete","original":"6d8412e3","signature":"matchWitnessStructureImpl(swift::ValueDecl*, swift::ValueDecl*, bool&, bool&)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"TypeChecker::witnessStructureMatches"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
@rethrows protocol a {
    b<c>(c ) rethrows
}
extension a {
    b<c>(c ) rethrows
  {
    #^^#
