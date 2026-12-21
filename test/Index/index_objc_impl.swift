// REQUIRES: objc_interop

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/mods)
// RUN: split-file --leading-lines %s %t

// We use `-index-store-path` to exercise a code path that used to crash; we
// aren't checking its output.
// RUN: %target-swift-frontend -emit-module -o %t/mods %t/ObjcImpl.swift -import-objc-header %t/objc_impl.h -target %target-stable-abi-triple -disable-objc-attr-requires-foundation-module -index-store-path %t/index-store
// RUN: %target-swift-ide-test -print-indexed-symbols -module-to-print ObjcImpl -source-filename none -I %t/mods -target %target-stable-abi-triple | %FileCheck %s -check-prefix=MODULE
// RUN: %target-swift-ide-test -print-indexed-symbols -source-filename %t/ObjcImpl.swift -import-objc-header %t/objc_impl.h -target %target-stable-abi-triple -disable-objc-attr-requires-foundation-module | %FileCheck %s

// Swift declarations implementing declarations in an Objective-C header have
// the same USRs as the declarations in the header.
// RUN: c-index-test core -print-source-symbols -- -x objective-c %t/objc_impl.h | %FileCheck %s -check-prefix=CLANG

//--- objc_impl.h
@interface NSObject
- (instancetype)init;
@end

@interface ObjCClass : NSObject
@property int someObjCDeclaredVar;
@end

@interface ObjCClass (Category)
- (void)categoryMethod;
@end

void implementedCFunc(int);

// CLANG: instance-method/acc-get/ObjC | someObjCDeclaredVar | c:objc(cs)ObjCClass(im)someObjCDeclaredVar |
// CLANG: instance-method/acc-set/ObjC | setSomeObjCDeclaredVar: | c:objc(cs)ObjCClass(im)setSomeObjCDeclaredVar: |
// CLANG: instance-property/ObjC | someObjCDeclaredVar | c:objc(cs)ObjCClass(py)someObjCDeclaredVar |
// CLANG: instance-method/ObjC | categoryMethod | c:objc(cs)ObjCClass(im)categoryMethod |
// CLANG: function/C | implementedCFunc | c:@F@implementedCFunc |

//--- ObjcImpl.swift
// MODULE: extension/ext-class/Swift | ObjCClass | s:e:c:objc(cs)ObjCClass(py)someObjCDeclaredVar | Def
// MODULE: class/Swift | ObjCClass | c:objc(cs)ObjCClass | Ref
// CHECK: [[@LINE+2]]:39 | extension/ext-class/Swift | ObjCClass | s:e:c:objc(cs)ObjCClass(py)someObjCDeclaredVar | Def
// CHECK: [[@LINE+1]]:39 | class/Swift | ObjCClass | c:objc(cs)ObjCClass | Ref
@_objcImplementation public extension ObjCClass {
  // MODULE: instance-property(public)/Swift | someObjCDeclaredVar | c:objc(cs)ObjCClass(py)someObjCDeclaredVar | Def
  // CHECK: [[@LINE+3]]:13 | instance-property(public)/Swift | someObjCDeclaredVar | c:objc(cs)ObjCClass(py)someObjCDeclaredVar | Def
  // CHECK: [[@LINE+2]]:13 | instance-method/acc-get/Swift | getter:someObjCDeclaredVar | c:objc(cs)ObjCClass(im)someObjCDeclaredVar | Def
  // CHECK: [[@LINE+1]]:13 | instance-method/acc-set/Swift | setter:someObjCDeclaredVar | c:objc(cs)ObjCClass(im)setSomeObjCDeclaredVar: | Def
  @objc var someObjCDeclaredVar: CInt = 1

  // Implicitly synthesized `override init()`:
  // MODULE: constructor(public)/Swift | init() | c:objc(cs)ObjCClass(im)init | Def
}

// CHECK: [[@LINE+1]]:43 | extension/ext-class/Swift | ObjCClass | s:e:c:objc(cs)ObjCClass(im)categoryMethod | Def
@objc(Category) @implementation extension ObjCClass {
  // CHECK: [[@LINE+1]]:8 | instance-method(internal)/Swift | categoryMethod() | c:objc(cs)ObjCClass(im)categoryMethod | Def
  func categoryMethod() {}
}

// MODULE: function(public)/Swift | implementedCFunc(_:) | c:@F@implementedCFunc | Def
// CHECK: [[@LINE+2]]:13 | function(public)/Swift | implementedCFunc(_:) | c:@F@implementedCFunc | Def
@implementation @_cdecl("implementedCFunc")
public func implementedCFunc(_: CInt) {}
