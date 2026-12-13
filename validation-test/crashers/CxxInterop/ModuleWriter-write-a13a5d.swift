// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"2b788128","signature":"(anonymous namespace)::ModuleWriter::write()","signatureAssert":"Assertion failed: (isAdmissibleType(First)), function Constraint","signatureNext":"printModuleContentsAsCxx"}
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-path /dev/null %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
struct a<b>: ~Escapable
  extension a
    extension a: Differentiable
