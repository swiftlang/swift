// {"frontendArgs":["-typecheck","-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null"],"kind":"custom","signature":"void swift::DeclAndTypePrinter::Implementation::printMembers<false, llvm::ArrayRef<swift::Decl*>>(llvm::ArrayRef<swift::Decl*>&&, swift::ClassDecl*)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"DeclAndTypePrinter::Implementation::visitClassDecl"}
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-path /dev/null %s
public
  class a
{
  public  b : Int { get }public
    class c: a
  {
    public    d->e<Int>struct e<f> {
    }
  }
}
