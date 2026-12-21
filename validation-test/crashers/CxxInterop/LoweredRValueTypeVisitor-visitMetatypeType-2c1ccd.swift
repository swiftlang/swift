// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"ef05c0d2","signature":"swift::Lowering::TypeConverter::computeLoweredRValueType(swift::TypeExpansionContext, swift::Lowering::AbstractionPattern, swift::CanType)::LoweredRValueTypeVisitor::visitMetatypeType(swift::CanTypeWrapper<swift::MetatypeType>)","signatureAssert":"Assertion failed: (origType.isTypeParameterOrOpaqueArchetype()), function visitMetatypeType","signatureNext":"Lowering::TypeConverter::getTypeLowering"}
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-path /dev/null %s
enum a<each b> {
  case x((repeat (each b).Type))
}
public func c() -> a<Int>
