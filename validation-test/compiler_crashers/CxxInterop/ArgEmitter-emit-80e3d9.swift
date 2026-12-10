// {"frontendArgs":["-emit-sil","-o","/dev/null","-cxx-interoperability-mode=default","-Xcc","-std=c++23"],"kind":"custom","signature":"(anonymous namespace)::ArgEmitter::emit(swift::Lowering::ArgumentSource&&, swift::Lowering::AbstractionPattern, bool, std::__1::optional<swift::AnyFunctionType::Param>)","signatureAssert":"Assertion failed: (arg.hasLValueType() == param.isIndirectInOut()), function emit","signatureNext":"ArgEmitter::emitSingleArg"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -I %S/Inputs/ArgEmitter-emit-80e3d9 -cxx-interoperability-mode=default -Xcc -std=c++23 %s
// REQUIRES: OS=macosx
import CxxMod
func a(b: inout Derived) {
  _ = b[0]
}
