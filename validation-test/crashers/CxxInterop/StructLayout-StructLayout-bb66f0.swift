// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"77c26596","signature":"swift::irgen::StructLayout::StructLayout(swift::irgen::IRGenModule&, std::__1::optional<swift::CanType>, swift::irgen::LayoutKind, swift::irgen::LayoutStrategy, llvm::ArrayRef<swift::irgen::TypeInfo const*>, llvm::StructType*)","signatureAssert":"Assertion failed: (!copyable), function StructLayout","signatureNext":"TypeConverter::convertStructType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-path /dev/null %s
extension Cell: Copyable
  struct a
    public func b
    :
      Cell<a>
