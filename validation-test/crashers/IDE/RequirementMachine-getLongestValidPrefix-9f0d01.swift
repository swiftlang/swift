// {"kind":"complete","original":"44c81255","signature":"swift::rewriting::RequirementMachine::getLongestValidPrefix(swift::rewriting::MutableTerm const&) const","signatureAssert":"Assertion failed: (prefix.empty() && \"Protocol symbol can only appear at the start of a type term\"), function getLongestValidPrefix","signatureNext":"RequirementMachine::getReducedTypeParameter"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
struct a<b protocol c { associatedtype d where d== Self typealias e = d}
protocol f : c protocol g: f extension a: c where b: g { h<i > where a == i, i.e #^^#
