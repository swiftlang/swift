// {"kind":"typecheck","original":"8ae61a64","signature":"swift::DeclContext::getASTContext() const","signatureNext":"ASTScopeImpl::getSourceManager"}
// RUN: not --crash %target-swift-frontend -typecheck %s
@a({
  let () = {
  }
})
var b
