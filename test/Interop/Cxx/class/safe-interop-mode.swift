
// RUN: rm -rf %t
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -Xcc -iapinotes-modules -Xcc %swift_src_root/stdlib/public/Cxx/std -Xcc -std=c++20 -I %t%{fs-sep}Inputs  %t%{fs-sep}test.swift -strict-memory-safety -enable-experimental-feature LifetimeDependence -cxx-interoperability-mode=default -diagnostic-style llvm -plugin-path %swift-plugin-dir -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}nonescapable.h 2>&1

// REQUIRES: swift_feature_LifetimeDependence
// REQUIRES: std_span

//--- Inputs/module.modulemap
module Test {
    header "nonescapable.h"
    requires cplusplus
}

//--- Inputs/nonescapable.h
#include "swift/bridging"
#include <span>
#include <vector>
#include <tuple>
#include <memory>

struct SWIFT_NONESCAPABLE View {
    __attribute__((swift_attr("@lifetime(immortal)")))
    View() : member(nullptr) {}
    __attribute__((swift_attr("@lifetime(copy p)")))
    View(const int *p [[clang::lifetimebound]]) : member(p) {}
    View(const View&) = default;
private:
    const int *member;
};

struct SWIFT_ESCAPABLE Owner {};

struct Unannotated { // expected-note 2 {{this type has unknown escapability: its member 'pointer' is a pointer or reference, and Swift cannot tell whether it owns what it points to}}
    Unannotated();
    int *pointer;
};

struct SWIFT_UNSAFE_REFERENCE UnsafeReference {};

struct SafeEscapableAggregate {
    int a;
    float b[5];
};

struct UnknownEscapabilityAggregate { // expected-note {{this type has unknown escapability: it depends on 'Unannotated', whose escapability is unknown}}
    SafeEscapableAggregate agg;
    Unannotated unann;
};

template <typename T> struct SWIFT_ESCAPABLE_IF(T) EscapableIfT { T t; };
using SafeEscapableIf = EscapableIfT<int>;

struct ConditionalMemberBeforePointer { // expected-note {{this type has unknown escapability: its member 'pointer' is a pointer or reference, and Swift cannot tell whether it owns what it points to}}
    SafeEscapableIf cond;
    int *pointer;
};

struct ConditionalMemberAfterPointer { // expected-note {{this type has unknown escapability: its member 'pointer' is a pointer or reference, and Swift cannot tell whether it owns what it points to}}
    int *pointer;
    SafeEscapableIf cond;
};

struct SharedPtrBeforePointer { // expected-note {{this type has unknown escapability: its member 'pointer' is a pointer or reference, and Swift cannot tell whether it owns what it points to}}
    std::shared_ptr<int> shared;
    int *pointer;
};

struct MyContainer {
    int begin() const { return 0; } // expected-note {{'begin' and 'end' are assumed to return iterators, which do not keep the underlying storage alive}}
    int end() const { return -1; }
};

using SpanOfInt = std::span<int>;
using SpanOfIntAlias = SpanOfInt;
using VecOfPtr = std::vector<int*>;
using VecOfInt = std::vector<int>;
using SafeTuple = std::tuple<int, int, int>;
using UnsafeTuple = std::tuple<int, int*, int>;

View safeFunc(View v1 [[clang::noescape]], View v2 [[clang::lifetimebound]]);
// Second non-escapable type is not annotated in any way.
void unsafeFunc(View v1 [[clang::noescape]], View v2); // expected-note {{non-'Escapable' parameter 'v2' has no lifetime annotation}}

// expected-warning@+1{{the returned type 'View' is annotated as non-'Escapable'; its lifetime dependencies must be annotated}}
View returnsViewNoAnnotation(const Owner &o); // expected-note {{this returns a non-'Escapable' value whose lifetime Swift had to infer; annotate the C++ declaration with SWIFT_LIFETIMEBOUND to say what the result depends on}}

// A function template is diagnosed, and so is the specialization Swift calls.
template <typename T>
// expected-warning@+1 2 {{the returned type 'View' is annotated as non-'Escapable'; its lifetime dependencies must be annotated}}
View returnsViewNoAnnotationTemplate(const T &t); // expected-note {{this returns a non-'Escapable' value whose lifetime Swift had to infer; annotate the C++ declaration with SWIFT_LIFETIMEBOUND to say what the result depends on}}

template <typename T>
View returnsViewLifetimeboundTemplate(const T &t [[clang::lifetimebound]]);

// The template parameter Swift imports is Escapable, so a value of it passed
// by value has no storage to borrow, as for a function that is not a template.
template <typename T>
View returnsViewFromValueTemplate(T t [[clang::lifetimebound]]); // expected-note {{Swift cannot represent the lifetime annotation on parameter 't', which has no borrowable storage}}

struct InferredNonEscapable {
  View v;
};
InferredNonEscapable returnsInferredNonEscapable(const Owner &o); // expected-note {{this returns a non-'Escapable' value whose lifetime Swift had to infer; annotate the C++ declaration with SWIFT_LIFETIMEBOUND to say what the result depends on}}

struct HasUnannotatedViewGetter {
  // expected-warning@+2{{the returned type 'View' is annotated as non-'Escapable'; its lifetime dependencies must be annotated}}
  // expected-error@+1{{cannot infer lifetime dependence on a method because 'self' is BitwiseCopyable, specify '@_lifetime(borrow self)'}}
  View getView() const; // expected-note {{this returns a non-'Escapable' value whose lifetime Swift had to infer; annotate the C++ declaration with SWIFT_LIFETIMEBOUND to say what the result depends on}}
};

// expected-warning@+2{{the returned type 'ViewWithUnannotatedCtor' is annotated as non-'Escapable'; its lifetime dependencies must be annotated}}
struct SWIFT_NONESCAPABLE ViewWithUnannotatedCtor {
    ViewWithUnannotatedCtor(const Owner &o); // expected-note {{this returns a non-'Escapable' value whose lifetime Swift had to infer; annotate the C++ declaration with SWIFT_LIFETIMEBOUND to say what the result depends on}}
private:
    const int *member;
};

View returnsViewLifetimebound(const Owner &o [[clang::lifetimebound]]);

// A lifetime dependency whose target is Escapable is dropped, so the annotation
// is not enforced: import the function as unsafe.
// expected-warning@+1{{the returned type 'Owner' is annotated as escapable; it cannot have lifetime dependencies}}
Owner returnsOwnerLifetimebound(const View &v [[clang::lifetimebound]]); // expected-note {{this lifetime annotation is ignored: the result is Escapable, so Swift drops the dependency}}

// A hand-written lifetime annotation says what the result depends on, so the
// importer neither asks for an annotation nor infers one.
__attribute__((swift_attr("@lifetime(borrow o)")))
View returnsViewHandWrittenLifetime(const Owner &o);

// expected-expansion@+4:6{{
//   expected-error@1{{cannot borrow the lifetime of 'byValue', which is passed by value on a function}}
// }}
__attribute__((swift_attr("@lifetime(borrow byValue)")))
View returnsViewByValueLifetime(Owner byValue);

__attribute__((swift_attr("safe")))
// expected-warning@+1{{the returned type 'View' is annotated as non-'Escapable'; its lifetime dependencies must be annotated}}
View returnsViewAuditedSafe(const Owner &o);

class SharedObject {
public:
  View getView() const [[clang::lifetimebound]]; // expected-note {{Swift cannot represent the lifetime annotation on 'self', which is imported as a class}}
private:
  int *p;
} SWIFT_SHARED_REFERENCE(retainSharedObject, releaseSharedObject);

View getViewFromSharedObject(SharedObject* p [[clang::lifetimebound]]); // expected-note {{Swift cannot represent the lifetime annotation on parameter 'p', which is imported as a class}}

inline void retainSharedObject(SharedObject *) {}
inline void releaseSharedObject(SharedObject *) {}

struct DerivedFromSharedObject : SharedObject {};

// Swift retains an unretained foreign reference result, so 'lifetimebound' on
// its source does not make the API unsafe.
class SharedParent {
public:
  SharedObject *getChild() const SWIFT_RETURNS_UNRETAINED;
  SharedObject *getChildLifetimebound() const [[clang::lifetimebound]] SWIFT_RETURNS_UNRETAINED;
  SharedObject *getChildLifetimeboundRetained() const [[clang::lifetimebound]] SWIFT_RETURNS_RETAINED;
} SWIFT_SHARED_REFERENCE(retainSharedParent, releaseSharedParent);

inline void retainSharedParent(SharedParent *) {}
inline void releaseSharedParent(SharedParent *) {}

SharedObject *childOfSharedParent(SharedParent *p [[clang::lifetimebound]]) SWIFT_RETURNS_UNRETAINED;
SharedObject *childOfOwner(const Owner &o [[clang::lifetimebound]]) SWIFT_RETURNS_UNRETAINED;
SharedObject *childOfOwnerByValue(Owner o [[clang::lifetimebound]]) SWIFT_RETURNS_UNRETAINED;

// Unsafety of a reference type is inherited by the types derived from it, just
// like for value types.
struct HasUnsafeReferenceBase : UnsafeReference {}; // expected-note {{'UnsafeReference' is annotated unsafe in C++}}
struct HasUnsafeReferenceBaseTransitively : HasUnsafeReferenceBase {}; // expected-note {{'UnsafeReference' is annotated unsafe in C++}}
struct SWIFT_SAFE WrapsUnsafeReferenceBase : UnsafeReference {};
struct DerivedFromWrapsUnsafeReferenceBase : WrapsUnsafeReferenceBase {};

class SWIFT_UNSAFE ExplicitlyUnsafeSharedObject {
} SWIFT_SHARED_REFERENCE(retainExplicitlyUnsafeSharedObject,
                         releaseExplicitlyUnsafeSharedObject);

inline void retainExplicitlyUnsafeSharedObject(ExplicitlyUnsafeSharedObject *) {}
inline void releaseExplicitlyUnsafeSharedObject(ExplicitlyUnsafeSharedObject *) {}

struct HasExplicitlyUnsafeSharedObjectBase : ExplicitlyUnsafeSharedObject {}; // expected-note {{'ExplicitlyUnsafeSharedObject' is annotated unsafe in C++}}

// The base class may be a class template specialization, as in CRTP.
template <class Derived>
struct SWIFT_UNSAFE_REFERENCE CRTPBase {};

struct HasCRTPBase : CRTPBase<HasCRTPBase> {}; // expected-note {{'CRTPBase' is annotated unsafe in C++}}
struct SWIFT_SAFE WrapsCRTPBase : CRTPBase<WrapsCRTPBase> {};

template <class T> struct DerivedFromParam : T {}; // expected-note {{'UnsafeReference' is annotated unsafe in C++}}
using HasUnsafeReferenceParamBase = DerivedFromParam<UnsafeReference>;

template <class T> struct MiddleTemplate : CRTPBase<MiddleTemplate<T>> {};
template <class T> struct BottomTemplate : MiddleTemplate<T> {}; // expected-note {{'CRTPBase' is annotated unsafe in C++}}
using HasCRTPBaseTransitively = BottomTemplate<int>;

struct OwnedData {
  SpanOfInt getView() const [[clang::lifetimebound]];
  void takeSharedObject(SharedObject *) const;
};

// A class template that throws away its type argument.
//
// If this template is instantiated with an unsafe type, it should be considered
// unsafe even if that type is never used.
template <typename> struct TTake {};

using TTakeInt = TTake<int>;
using TTakePtr = TTake<int *>;
using TTakeSafeTuple = TTake<SafeTuple>;
using TTakeUnsafeTuple = TTake<UnsafeTuple>;

struct HoldsShared {
  SharedObject* obj;

  // expected-warning@+1 {{SWIFT_RETURNS_INDEPENDENT_VALUE has no effect on 'getObj'; it returns a pointer to foreign reference type 'SharedObject'}}
  SharedObject* getObj() const SWIFT_RETURNS_INDEPENDENT_VALUE
                               SWIFT_RETURNS_UNRETAINED;
};

template <typename F, typename S> struct SWIFT_ESCAPABLE_IF(F, S) TTake2 {};
template <typename T> struct PassThru { // expected-note {{this type has unknown escapability: it depends on 'IsUnsafe', whose escapability is unknown}}
  T field;
};
struct IsUnsafe { int *p; }; // expected-note 2 {{this type has unknown escapability: its member 'p' is a pointer or reference, and Swift cannot tell whether it owns what it points to}}
struct HasUnsafe : TTake2<PassThru<HasUnsafe>, IsUnsafe> {}; // expected-note {{this type has unknown escapability: it depends on 'IsUnsafe', whose escapability is unknown}}
using AlsoUnsafe = PassThru<HasUnsafe>;

struct SWIFT_UNSAFE ExplicitlyUnsafeStruct {};
struct HasUnsafeMember { // expected-note {{'ExplicitlyUnsafeStruct' is annotated unsafe in C++}}
  HasUnsafeMember();
  ExplicitlyUnsafeStruct member;
};

struct HasUnsafeBase : ExplicitlyUnsafeStruct { // expected-note {{'ExplicitlyUnsafeStruct' is annotated unsafe in C++}}
  HasUnsafeBase();
};

struct SWIFT_SAFE WrapsUnsafeMember {
  WrapsUnsafeMember();
  ExplicitlyUnsafeStruct member;
};

struct SWIFT_SAFE WrapsUnsafeBase : ExplicitlyUnsafeStruct {
  WrapsUnsafeBase();
};

struct SWIFT_SAFE WrapsUnannotatedMember {
  WrapsUnannotatedMember();
  Unannotated member;
};

//--- test.swift

import Test
import CxxStdlib
#if canImport(CoreFoundation)
import CoreFoundation
#endif

func useUnsafeParam(x: Unannotated) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
 _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
}

@available(SwiftStdlib 5.8, *)
func useUnsafeParam2(x: UnsafeReference) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
}

func useUnsafeParam3(x: UnknownEscapabilityAggregate) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
}

func useConditionalMemberBeforePointer(x: ConditionalMemberBeforePointer) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
}

func useConditionalMemberAfterPointer(x: ConditionalMemberAfterPointer) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
}

func useSharedPtrBeforePointer(x: SharedPtrBeforePointer) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
}

func useSafeEscapableIf(x: SafeEscapableIf) {
  _ = x
}

func useSafeParams(x: Owner, y: View, z: SafeEscapableAggregate, c: MyContainer) {
    // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
    let _ = c.__beginUnsafe() // expected-note{{reference to unsafe instance method '__beginUnsafe()'}}
    // expected-warning@-1{{'__beginUnsafe()' is deprecated: renamed to 'begin()'}}
    // expected-note@-2{{use 'begin()' instead}}
}

#if canImport(CoreFoundation)
func useCfType(x: CFArray) {
  _ = x
}
#endif

func useString(x: std.string) {
  _ = x
}

func useVecOfPtr(x: VecOfPtr) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
}

func useVecOfInt(x: VecOfInt) {
  _ = x
}

func useSafeTuple(x: SafeTuple) {
  _ = x
}

func useUnsafeTuple(x: UnsafeTuple) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
}

func useCppSpan(x: SpanOfInt) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
  _ = x.size()
}

func useCppSpan2(x: SpanOfIntAlias) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
}

func useCppSpan3() -> SpanOfInt {
  let x = OwnedData()
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  return x.getView() // expected-note {{reference to instance method 'getView()' involves unsafe type 'SpanOfInt'}}
}

func useSafeLifetimeAnnotated(v: View) {
    let _ = safeFunc(v, v)
}

func useUnsafeLifetimeAnnotated(v: View) {
    // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
    unsafeFunc(v, v) // expected-note{{reference to unsafe global function 'unsafeFunc'}}
}

func useInferredLifetimeDependency(o: Owner, g: HasUnannotatedViewGetter) {
    // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
    let _ = returnsViewNoAnnotation(o) // expected-note{{reference to unsafe global function 'returnsViewNoAnnotation'}}
    // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
    let _ = returnsViewNoAnnotationTemplate(o) // expected-note{{reference to unsafe global function 'returnsViewNoAnnotationTemplate'}}
    // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
    let _ = returnsViewFromValueTemplate(o) // expected-note{{reference to unsafe global function 'returnsViewFromValueTemplate'}}
    // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
    let _ = returnsInferredNonEscapable(o) // expected-note{{reference to unsafe global function 'returnsInferredNonEscapable'}}
    // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
    let _ = g.getView() // expected-note{{reference to unsafe instance method 'getView()'}}
    // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
    let _ = ViewWithUnannotatedCtor(o) // expected-note{{reference to unsafe initializer 'init(_:)'}}
}

func useDefaultConstructedView() {
    let _ = View()
}

func useAnnotatedLifetimeDependency(o: Owner) {
    let _ = returnsViewLifetimebound(o)
    let _ = returnsViewLifetimeboundTemplate(o)
    let _ = returnsViewHandWrittenLifetime(o)
    let _ = returnsViewByValueLifetime(o)
    let _ = returnsViewAuditedSafe(o)
}

func useEscapableLifetimeDependency(v: View) {
    // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
    let _ = returnsOwnerLifetimebound(v) // expected-note{{reference to unsafe global function 'returnsOwnerLifetimebound'}}
}

@available(SwiftStdlib 5.8, *)
func useSharedReference(frt: SharedObject, x: OwnedData) {
  let _ = frt
  x.takeSharedObject(frt)
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  let _ = frt.getView() // expected-note{{reference to unsafe instance method 'getView()'}}
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  let _ = getViewFromSharedObject(frt) // expected-note{{reference to unsafe global function 'getViewFromSharedObject'}}
}

@available(SwiftStdlib 5.8, *)
func useLifetimeboundSharedReference(p: SharedParent, o: Owner) {
  let _ = p.getChild()
  let _ = p.getChildLifetimebound()
  let _ = p.getChildLifetimeboundRetained()
  let _ = childOfSharedParent(p)
  let _ = childOfOwner(o)
  let _ = childOfOwnerByValue(o)
}

@available(SwiftStdlib 5.8, *)
func useSharedReference(frt: DerivedFromSharedObject, h: HoldsShared) {
  let _ = frt
  let _ = h.getObj()
}

@available(SwiftStdlib 5.8, *)
func unsafeReferenceBases(a: HasUnsafeReferenceBase,
                          b: HasUnsafeReferenceBaseTransitively,
                          c: WrapsUnsafeReferenceBase,
                          d: DerivedFromWrapsUnsafeReferenceBase,
                          e: ExplicitlyUnsafeSharedObject,
                          f: HasExplicitlyUnsafeSharedObjectBase,
                          g: HasCRTPBase,
                          h: WrapsCRTPBase,
                          i: HasUnsafeReferenceParamBase,
                          j: HasCRTPBaseTransitively) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = a // expected-note{{reference to parameter 'a' involves unsafe type}}
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = b // expected-note{{reference to parameter 'b' involves unsafe type}}
  _ = c
  _ = d
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = e // expected-note{{reference to parameter 'e' involves unsafe type}}
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = f // expected-note{{reference to parameter 'f' involves unsafe type}}
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = g // expected-note{{reference to parameter 'g' involves unsafe type}}
  _ = h
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = i // expected-note{{reference to parameter 'i' involves unsafe type}}
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = j // expected-note{{reference to parameter 'j' involves unsafe type}}
}

func useTTakeInt(x: TTakeInt) {
  _ = x
}

func useTTakePtr(x: TTakePtr) {
  _ = x
}

func useTTakeSafeTuple(x: TTakeSafeTuple) {
  _ = x
}

func useTTakeUnsafeTuple(x: TTakeUnsafeTuple) {
  _ = x
}

func useTTakeUnsafeTuple(x: HasUnsafe) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
}

func useTTakeUnsafeTuple(x: AlsoUnsafe) {
  // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  _ = x // expected-note{{reference to parameter 'x' involves unsafe type}}
}

func explicitlyUnsafeTypes(a: ExplicitlyUnsafeStruct, 
                           b: HasUnsafeMember,
                           c: HasUnsafeBase,
                           d: WrapsUnsafeMember,
                           e: WrapsUnsafeBase,
                           f: WrapsUnannotatedMember) {
 // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
 _ = a // expected-note{{reference to parameter 'a' involves unsafe type}} 
 // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
 _ = b // expected-note{{reference to parameter 'b' involves unsafe type}}
 // expected-warning@+1{{expression uses unsafe constructs but is not marked with 'unsafe'}}
 _ = c // expected-note{{reference to parameter 'c' involves unsafe type}}
 _ = d
 _ = e
 _ = f
}
