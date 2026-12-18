// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-enable-library-evolution","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"985f1a29","signature":"swift::irgen::TypeConverter::convertBuiltinFixedArrayType(swift::BuiltinFixedArrayType*)","signatureNext":"TypeConverter::convertType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -enable-library-evolution -cxx-interoperability-mode=default -emit-clang-header-path /dev/null %s
public
  enum a<b>
{
  case (InlineArray<2, a>)
}
public func c<d>()
: a<d>
