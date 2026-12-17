// {"aliases":["swift::SourceManager::openVirtualFile(swift::SourceLoc, llvm::StringRef, int)"],"kind":"complete","signature":"swift::Parser::parseLineDirective(bool)","signatureAssert":"Assertion failed: (isNewFile), function parseLineDirective","signatureNext":"Parser::parseBraceItems"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
func g() {
  #^A^#
}
func f() {
  #sourceLocation(file:"",line:900)
  #^B^#
}
