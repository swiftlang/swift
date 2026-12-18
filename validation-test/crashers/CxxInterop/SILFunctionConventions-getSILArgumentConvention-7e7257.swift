// {"extraArgs":["-enable-sil-opaque-values","-cxx-interoperability-mode=default"],"kind":"emit-silgen","signature":"swift::SILFunctionConventions::getSILArgumentConvention(unsigned int) const","signatureAssert":"Assertion failed: (index < getNumSILArguments()), function getSILArgumentConvention","signatureNext":"SILBasicBlock::createFunctionArgument"}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values -cxx-interoperability-mode=default -I %t/Inputs %t/test.swift
// REQUIRES: objc_interop
//--- Inputs/module.modulemap
module Library {
  header "library.h"
  requires cplusplus
}

//--- Inputs/library.h
struct Widget {
  Widget() noexcept;
  Widget(const Widget &) noexcept;
  ~Widget();
};
void take(Widget (^ _Nonnull)()) noexcept;

//--- test.swift
import Library
func a() {
  take { Widget() }
}
