// {"extraArgs":["-cxx-interoperability-mode=default"],"kind":"emit-silgen","signature":"(anonymous namespace)::ObjCMethodConventions::getResult(swift::Lowering::TypeLowering const&) const","signatureAssert":"Assertion failed: (resultType->isObjCRetainableType() || isPointerImportedAsClass(tl, resultType)), function getResult","signatureNext":"DestructureResults::destructure"}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -cxx-interoperability-mode=default -I %t/Inputs %t/test.swift
// REQUIRES: objc_interop
//--- Inputs/module.modulemap
module Library {
  header "library.h"
  requires objc, cplusplus
}

//--- Inputs/library.h
struct Widget;
void retainWidget(Widget *_Nonnull);
void releaseWidget(Widget *_Nonnull);

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:retainWidget")))
__attribute__((swift_attr("release:releaseWidget"))) Widget {
  int value;
};

@interface Gadget
- (Widget &)widget;
@end

//--- test.swift
import Library
func use(_ g: Gadget) { _ = g.widget() }
