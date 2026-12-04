// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend %t/main.swift -emit-ir -o - -cxx-interoperability-mode=default -import-objc-header %t/arc-structs.h -Xcc -fobjc-arc | %FileCheck %s
// RUN: %target-swift-frontend %t/main.swift -emit-ir -o - -cxx-interoperability-mode=default -import-objc-header %t/arc-structs.h -Xcc -fobjc-arc | %FileCheck %s --check-prefix=SRET
// RUN: %target-swift-frontend %t/negative.swift -typecheck -cxx-interoperability-mode=default -import-objc-header %t/arc-structs.h -Xcc -fobjc-arc -verify

// REQUIRES: objc_interop

// Referencing an imported @objc protocol whose methods return structs with
// __strong references must not crash swift-frontend in
// ObjCMethodConventions::getResult (the retainable-result assertion).
// The structs import as directly-returned loadable values, and emitting
// ObjC metadata for the protocol must assign them a convention instead of
// asserting.

// The selector references in the emitted ObjC metadata prove emission ran
// for every struct-returning method (the original crash was an assertion
// during exactly this emission).
// CHECK-DAG: L_selector_data(pointInfo)
// CHECK-DAG: L_selector_data(currentInfo)
// CHECK-DAG: L_selector_data(boxedInfo)
// CHECK-DAG: L_selector_data(nestedInfo)
// CHECK-DAG: L_selector_data(cxxBoxedInfo)

//--- arc-structs.h
#import <Foundation/Foundation.h>

// Visible in both C and C++ modes: a plain struct with strong references.
struct ARCPointInfo {
  id _Nullable object;
  double x;
  double y;
};

struct ARCBox {
  NSString *_Nullable name;
  id _Nullable object;
};

struct ARCWrapper {
  struct ARCBox box;
  int depth;
};

#if __cplusplus
// A C++ struct whose only non-triviality is its __strong field. Clang
// treats it as trivial for calls, so it imports as a directly-returned
// loadable value, exercising the same convention path as the C structs.
struct CXXARCBox {
  id _Nullable object;
  int tag;
};

// A polymorphic record whose only non-triviality is its __strong field.
// Unlike CXXARCBox it is address-only, so it crosses @objc boundaries
// indirectly (sret) rather than as a directly-returned loadable value.
struct PolyARCBox {
  virtual void anchor() {}
  id _Nullable object;
  int tag;
};
PolyARCBox makePoly(void);
#endif

NS_SWIFT_NAME(ARCStructTestProtocol)
@protocol ARCStructTestProtocol <NSObject>

- (struct ARCPointInfo)pointInfo;

@property (nonatomic, readonly) struct ARCPointInfo currentInfo;

- (struct ARCBox)boxedInfo;

- (struct ARCWrapper)nestedInfo;

#if __cplusplus
- (struct CXXARCBox)cxxBoxedInfo;
#endif

- (void)takePoint:(struct ARCPointInfo)point;
- (struct ARCPointInfo)transformPoint:(struct ARCPointInfo)point scale:(double)scale;

@end

#if __cplusplus
NS_SWIFT_NAME(PolyARCBoxProvider)
@protocol PolyARCBoxProvider <NSObject>

- (struct PolyARCBox)makeBox;
- (void)consumeBox:(struct PolyARCBox)box;

@end
#endif

#if __cplusplus
#include <string>
// A struct with genuinely non-trivial C++ state stays out of @objc
// signatures (see negative.swift).
struct HasString {
  std::string s;
  int tag;
};
#endif

//--- main.swift
import Foundation

public func useProtocol(_ p: ARCStructTestProtocol) {
  _ = p.pointInfo()
  _ = p.currentInfo
  _ = p.boxedInfo()
  _ = p.nestedInfo()
  _ = p.cxxBoxedInfo()
}

// A Swift-authored @objc class can vend methods returning the struct de
// novo, and parameters work in both directions: calls through the imported
// protocol and Swift overrides implementing it. The selector references in
// the emitted ObjC metadata prove emission ran for each of them.
// CHECK-DAG: L_selector_data(takePoint:)
// CHECK-DAG: L_selector_data(transformPoint:scale:)
// CHECK-DAG: L_selector_data(vendPoint)
public func useParams(_ p: ARCStructTestProtocol, _ pt: ARCPointInfo) {
  p.takePoint(pt)
  _ = p.transformPoint(pt, scale: 2.0)
}

open class SwiftVendor : NSObject {
  @objc open func vendPoint() -> ARCPointInfo {
    return ARCPointInfo(object: nil, x: 0, y: 0)
  }

  @objc open var storedPoint = ARCPointInfo(object: nil, x: 0, y: 0)
}

open class SwiftParamImpl : NSObject, ARCStructTestProtocol {
  @objc open func pointInfo() -> ARCPointInfo {
    return ARCPointInfo(object: nil, x: 0, y: 0)
  }
  @objc open var currentInfo: ARCPointInfo {
    return ARCPointInfo(object: nil, x: 0, y: 0)
  }
  @objc open func boxedInfo() -> ARCBox {
    return ARCBox(name: nil, object: nil)
  }
  @objc open func nestedInfo() -> ARCWrapper {
    return ARCWrapper(box: ARCBox(name: nil, object: nil), depth: 0)
  }
  @objc open func cxxBoxedInfo() -> CXXARCBox {
    return CXXARCBox(object: nil, tag: 0)
  }
  @objc open func takePoint(_ point: ARCPointInfo) {}
  @objc open func transformPoint(_ point: ARCPointInfo, scale: Double) -> ARCPointInfo {
    return point
  }
}

// The vendored value carries +1 ownership across the ObjC thunk: the thunk
// stores the returned contents directly to the caller's slot.
// CHECK-LABEL: define internal void @"$s{{.*}}SwiftVendorC9vendPoint{{.*}}To"
// CHECK: store ptr {{.*}}, ptr %.object
// CHECK: ret void

// A live object round-trips with balanced retains across a struct
// parameter call.
// CHECK-LABEL: define swiftcc void @"$s{{.*}}roundTrip{{.*}}"
// CHECK: call ptr @llvm.objc.retain
// CHECK: call ptr @swift_unknownObjectRetain
// CHECK: call void @swift_unknownObjectRelease
public func roundTrip(_ p: ARCStructTestProtocol, _ o: NSObject) {
  let pt = ARCPointInfo(object: o, x: 1, y: 2)
  p.takePoint(pt)
  _ = p.transformPoint(pt, scale: 2.0)
}

// An address-only record crosses @objc boundaries indirectly: calls go
// through sret and thunks return through the caller's slot, with
// destruction through the C++ special members.
// SRET-DAG: L_selector_data(consumeBox:)
// SRET-DAG: L_selector_data(makeBox)
// SRET-DAG: L_selector_data(vendBox)
public func useBox(_ p: PolyARCBoxProvider, _ b: PolyARCBox) {
  p.consumeBox(b)
  _ = p.makeBox()
}

// The call lowers to a struct-return message send.
// SRET-DAG: define swiftcc void @"$s{{.*}}useBox{{.*}}"
// SRET-DAG: objc_msgSend(ptr noalias sret(

// The vendored thunk returns through the caller's sret slot.
// SRET-DAG: define internal void @"$s{{.*}}SwiftBoxVendor{{.*}}To"(ptr noalias sret(
// The override thunk takes the record indirectly.
// SRET-DAG: define internal void @"$s{{.*}}SwiftBoxImpl{{.*}}To"(ptr %0, ptr %1, ptr %2)
open class SwiftBoxVendor : NSObject {
  @objc open func vendBox() -> PolyARCBox {
    return makePoly()
  }
}

open class SwiftBoxImpl : NSObject, PolyARCBoxProvider {
  @objc open func makeBox() -> PolyARCBox {
    return makePoly()
  }
  @objc open func consumeBox(_ box: PolyARCBox) {}
}

//--- negative.swift
import Foundation

// Structs with genuinely non-trivial C++ state stay out of @objc
// signatures, even though ARC-only records are now allowed.
open class BadVendor : NSObject {
  @objc open func f() -> HasString { fatalError() } // expected-error {{instance method cannot be marked '@objc' because its result type cannot be represented in Objective-C}}
  // expected-note@-1 {{non-trivial C++ classes cannot be represented in Objective-C}}
}

// The same type in a global function gets a note pointing at '@_expose(Cxx)'
// when C++ interop is enabled, since the global never touches the ObjC
// runtime. The method above gets no such note.
@objc func globalVendHasString() -> HasString { fatalError() } // expected-error {{global function cannot be marked '@objc' because its result type cannot be represented in Objective-C}}
// expected-note@-1 {{non-trivial C++ classes cannot be represented in Objective-C}}
// expected-note@-2 {{this type can be exposed to C++ with '@_expose(Cxx)'}}
@objc func globalTakeHasString(_ h: HasString) {} // expected-error {{global function cannot be marked '@objc' because the type of the parameter cannot be represented in Objective-C}}
// expected-note@-1 {{non-trivial C++ classes cannot be represented in Objective-C}}
// expected-note@-2 {{this type can be exposed to C++ with '@_expose(Cxx)'}}
