// {"kind":"complete","original":"402aae2c","signature":"swift::TypeBase::getContextSubstitutions(swift::DeclContext const*, swift::GenericEnvironment*)","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"TypeBase::getMemberSubstitutions"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a
  enum b<c, d>: a {
    e { switch self { case .
    #^^#}
    }
  }
  extension a {
    enum f<g {
      case (
