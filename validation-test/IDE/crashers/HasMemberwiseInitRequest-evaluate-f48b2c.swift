// {"kind":"complete","original":"2cf2544e","signature":"swift::HasMemberwiseInitRequest::evaluate(swift::Evaluator&, swift::StructDecl*, swift::MemberwiseInitKind) const","signatureAssert":"Assertion failed: (regularProps.size() <= compatProps.size() && \"Must be superset\"), function evaluate","signatureNext":"HasMemberwiseInitRequest::OutputType"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
@propertyWrapper struct a {
  var wrappedValue: b
  var projectedValue
  struct c {
    #^^#    var d
    @_projectedValueProperty(d) @a var e = <#expression#>
  }
}
