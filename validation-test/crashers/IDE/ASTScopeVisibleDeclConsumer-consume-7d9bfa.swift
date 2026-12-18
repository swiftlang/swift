// {"kind":"complete","original":"831da109","signature":"(anonymous namespace)::ASTScopeVisibleDeclConsumer::consume(llvm::ArrayRef<swift::ValueDecl*>, swift::NullablePtr<swift::DeclContext>)","signatureAssert":"Assertion failed: (detail::isPresent(Val) && \"dyn_cast on a non-existent value\"), function dyn_cast","signatureNext":"ASTScopeImpl::lookupLocalBindingsInPattern"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
{
  @abi(func & ()) var a {
    #^^#
  }
}
