// {"extraArgs":["-enable-library-evolution","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null","-emit-clang-header-min-access","internal","-experimental-lazy-typecheck"],"kind":"typecheck","original":"4abe39a0","signature":"swift::Lowering::TypeConverter::getTypeLowering(swift::Lowering::AbstractionPattern, swift::Type, swift::TypeExpansionContext)","signatureAssert":"Assertion failed: (false), function verifyTrivialLowering","signatureNext":"TypeClassifierBase::visitEnumType"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-library-evolution -cxx-interoperability-mode=default -emit-clang-header-path /dev/null -emit-clang-header-min-access internal -experimental-lazy-typecheck %s
public
  struct a
{
  enum b: BitwiseCopyable {
    case c(Self)
  }
}
