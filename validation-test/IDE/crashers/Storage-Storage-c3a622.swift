// {"isDeterministic":false,"kind":"complete","original":"1f6cdbf6","signature":"swift::rewriting::Symbol::Storage::Storage(swift::rewriting::Symbol::Kind, swift::CanType, llvm::ArrayRef<swift::rewriting::Term>)","signatureAssert":"Assertion failed: (!type->hasUnboundGenericType()), function Storage","signatureNext":"Symbol::forConcreteType"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
// REQUIRES: non_deterministic_crasher
struct a<b protocol c { associatedtype d }
class e<f>: c { typealias d = a init {
#^^#}
} extension c { g<h, i where Self: e<i>, h == d
