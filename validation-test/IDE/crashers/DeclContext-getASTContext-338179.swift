// {"kind":"complete","original":"09a50297","signature":"swift::DeclContext::getASTContext() const","signatureNext":"CodeCompletionCallbacksImpl::readyForTypeChecking"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
@a(b throws  #^^# var c
