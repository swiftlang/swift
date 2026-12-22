// {"kind":"complete","original":"634fdfe5","signature":"swift::rewriting::RewriteSystem::initialize(bool, llvm::ArrayRef<swift::ProtocolDecl const*>, std::__1::vector<swift::rewriting::Rule, std::__1::allocator<swift::rewriting::Rule>>&&, std::__1::vector<std::__1::pair<swift::rewriting::MutableTerm, swift::rewriting::MutableTerm>, std::__1::allocator<std::__1::pair<swift::rewriting::MutableTerm, swift::rewriting::MutableTerm>>>&&, std::__1::vector<std::__1::pair<swift::rewriting::MutableTerm, swift::rewriting::MutableTerm>, std::__1::allocator<std::__1::pair<swift::rewriting::MutableTerm, swift::rewriting::MutableTerm>>>&&)","signatureNext":"RequirementMachine::initWithWrittenRequirements"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a: b {
  associatedtype c
}
class b: a {
#^^# protocol d: a
    protocol e {
      associatedtype f: a
    }
    g<h: e where h: d
