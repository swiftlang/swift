// {"isDeterministic":false,"kind":"complete","original":"1f6cdbf6","signature":"swift::CanTypeVisitor<swift::TypeMatcher<desugarSameTypeRequirement(swift::Requirement, swift::SourceLoc, llvm::SmallVectorImpl<swift::Requirement>&, llvm::SmallVectorImpl<swift::InverseRequirement>&, llvm::SmallVectorImpl<swift::rewriting::RequirementError>&)::Matcher>::MatchVisitor, bool, swift::Type, swift::Type>::visit(swift::CanType, swift::Type, swift::Type)","signatureNext":"desugarRequirement"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
// REQUIRES: non_deterministic_crasher
struct a<b
  protocol d {
    associatedtype c
  }
  class e<f>: d {
    typealias c = a
    init {
      #^^#
    }
  }
  extension d {
    g<h where Self: e<h>, i == c
