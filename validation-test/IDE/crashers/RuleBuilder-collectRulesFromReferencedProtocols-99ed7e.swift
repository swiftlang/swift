// {"kind":"complete","original":"743ac448","signature":"swift::rewriting::RuleBuilder::collectRulesFromReferencedProtocols()","signatureNext":"RuleBuilder::initWithGenericSignature"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
class a
  class b: c
    protocol d: c
      protocol c {
        associatedtype e where e: a, e: c, e: b
        extension d {
          #^^#
