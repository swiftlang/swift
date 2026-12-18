// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-silgen","original":"3fe146dd","signature":"swift::ValueDecl::dumpRef(llvm::raw_ostream&) const","signatureAssert":"Assertion failed: (nominal && \"Should have already recognized that the MainType decl \" \"isn't applicable to decls other than NominalTypeDecls\"), function evaluate"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -experimental-allow-module-with-compiler-errors %s
@main extension
