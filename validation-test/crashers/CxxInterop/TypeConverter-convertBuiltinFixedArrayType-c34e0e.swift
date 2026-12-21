// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-enable-library-evolution","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"985f1a29","signature":"swift::irgen::TypeConverter::convertBuiltinFixedArrayType(swift::BuiltinFixedArrayType*)","signatureNext":"TypeConverter::convertType"}
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -enable-library-evolution -cxx-interoperability-mode=default -emit-clang-header-path /dev/null %s
public
  enum a<b>
{
  case x(InlineArray<2, a>)
}
public func c<d>()
-> a<d>
