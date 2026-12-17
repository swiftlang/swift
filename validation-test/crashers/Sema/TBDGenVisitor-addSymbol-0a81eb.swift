// {"extraArgs":["-enable-library-evolution","-emit-api-descriptor-path","/dev/null","-experimental-lazy-typecheck"],"kind":"typecheck","original":"092a130b","signature":"swift::tbdgen::TBDGenVisitor::addSymbol(llvm::StringRef, swift::SymbolSource, llvm::MachO::SymbolFlags, llvm::MachO::EncodeKind)","signatureAssert":"Assertion failed: (false && \"TBDGen symbol appears twice\"), function addSymbolInternal","signatureNext":"TBDGenVisitor::addLinkEntity"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-library-evolution -emit-api-descriptor-path /dev/null -experimental-lazy-typecheck %s
protocol a {
}
public
  struct b
{
  public
    subscript(c: d) -> a
  {
  }
  public
    subscript(c: d) -> a
  {
  }
}
