// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-sil","original":"3fe146dd","signature":"swift::ValueDecl::dumpRef(llvm::raw_ostream&) const","signatureAssert":"Assertion failed: (nominal && \"Should have already recognized that the MainType decl \" \"isn't applicable to decls other than NominalTypeDecls\"), function evaluate"}
// RUN: not --crash %target-swift-frontend -emit-sil -experimental-allow-module-with-compiler-errors %s
@main extension
