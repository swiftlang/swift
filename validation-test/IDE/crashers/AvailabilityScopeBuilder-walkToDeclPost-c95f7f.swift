// {"extraArgs":["-language-mode","6"],"kind":"complete","original":"703e3b53","signature":"(anonymous namespace)::AvailabilityScopeBuilder::walkToDeclPost(swift::Decl*)","signatureAssert":"Assertion failed: (DeclBodyContextStack.back().BodyScopes.empty()), function walkToDeclPost","signatureNext":"Traversal::doIt"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -swift-version 6 -source-filename %s
@propertyWrapper public struct a {
  public wrappedValue: 0 public var projectedValue
#^^#
  public var b: Int = 0
  @_projectedValueProperty(b) @a var c
}
