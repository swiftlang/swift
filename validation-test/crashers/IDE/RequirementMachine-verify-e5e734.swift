// {"kind":"complete","original":"bca82151","signature":"swift::rewriting::RequirementMachine::verify(swift::rewriting::MutableTerm const&) const","signatureNext":"RequirementMachine::requiresClass"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a protocol b { associatedtype c }
protocol d { associatedtype c var e: c }
struct f: d { e: some a }
extension b { g e: c struct h<i, j> : b where j == f.c { typealias c = j func k { h#^^#
