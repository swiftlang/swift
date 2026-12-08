// {"kind":"complete","original":"f86390fa","signature":"getRequirementMachine","signatureAssert":"Assertion failed: (assocType != nullptr && \"Need to look harder\"), function getAssociatedType"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a {
  typealias b
}
protocol c: a where d == e.b
  protocol f: c {
    &
  }
  struct e: f
    =
    #^^#
