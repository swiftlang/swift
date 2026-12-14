// {"kind":"complete","original":"232d94bb","signature":"lookupDeclsFromProtocolsBeingConformedTo(swift::Type, swift::VisibleDeclConsumer&, (anonymous namespace)::LookupState, swift::DeclContext const*, swift::DeclVisibilityKind, llvm::SmallPtrSet<swift::TypeDecl const*, 8u>&)","signatureNext":"lookupVisibleMemberDeclsImpl"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
func a<b: ~Copyable>() {
  @_nonSendable class c {
    #^^#
  }
}
