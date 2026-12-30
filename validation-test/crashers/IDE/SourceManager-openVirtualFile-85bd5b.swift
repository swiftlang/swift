// {"aliases":["swift::Parser::parseLineDirective(bool)"],"kind":"complete","signature":"swift::SourceManager::openVirtualFile(swift::SourceLoc, llvm::StringRef, int)","signatureAssert":"Assertion failed: (!existingFile.Range.contains(loc) && \"must close current open file first\"), function openVirtualFile","signatureNext":"Parser::parseLineDirective"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
func g() {
  #^A^#
}
func f() {
  #sourceLocation(file:"",line:900)
  #^B^#
}
