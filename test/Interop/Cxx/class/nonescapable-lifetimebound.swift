// RUN: rm -rf %t
// RUN: split-file %s %t
// RUN: %target-swift-frontend  -I %t/Inputs -emit-sil %t/test.swift -enable-experimental-feature LifetimeDependence -cxx-interoperability-mode=default -diagnostic-style llvm 2>&1 | %FileCheck %s
// RUN: %target-swift-frontend  -I %t/Inputs -emit-sil %t/test.swift -cxx-interoperability-mode=default -diagnostic-style llvm 2>&1 | %FileCheck %s
// RUN: %target-swift-frontend  -I %t%{fs-sep}Inputs -emit-sil -verify %t%{fs-sep}escaping_scopes.swift -enable-experimental-feature Lifetimes -cxx-interoperability-mode=default -diagnostic-style llvm -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}nonescapable.h
// RUN: %target-swift-frontend  -I %t%{fs-sep}Inputs -typecheck -verify -verify-ignore-unrelated %t%{fs-sep}variadic.swift -cxx-interoperability-mode=default
// RUN: %target-swift-frontend  -I %t%{fs-sep}Inputs -typecheck -verify %t%{fs-sep}explicit_specialization.swift -cxx-interoperability-mode=default -diagnostic-style llvm -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}explicit-specialization.h

// REQUIRES: swift_feature_LifetimeDependence
// REQUIRES: swift_feature_Lifetimes

//--- Inputs/module.modulemap
module Test {
    header "nonescapable.h"
    requires cplusplus
}

module ExplicitSpecialization {
    header "explicit-specialization.h"
    requires cplusplus
}

//--- Inputs/explicit-specialization.h
#include "swift/bridging"

struct SWIFT_NONESCAPABLE SpecView {
    SpecView(const SpecView &) = default;
    const int *p;
};

struct SpecOwner { int data; };

// A call is type checked against the primary template, so annotating only the
// explicit specialization that is called is not enough.
// expected-warning@+2 {{the returned type 'SpecView' is annotated as non-'Escapable'; its lifetime dependencies must be annotated}}
// expected-error@+1 {{a function cannot return a non-'Escapable' result}}
template <typename T> SpecView viewOnlyFromSpecialization(const SpecOwner &o, T);
template <>
SpecView
viewOnlyFromSpecialization<int>(const SpecOwner &o [[clang::lifetimebound]],
                                int);

//--- explicit_specialization.swift

import ExplicitSpecialization

func viaUnannotatedPrimaryTemplate(_ o: SpecOwner) {
  let _ = viewOnlyFromSpecialization(o, CInt(0))
}

//--- Inputs/nonescapable.h
#include "swift/bridging"

struct SWIFT_NONESCAPABLE View {
    View() : member(nullptr) {}
    View(const int *p [[clang::lifetimebound]]) : member(p) {}
    View(const View&) = default;
private:
    const int *member;
    friend struct OtherView;
};

struct SWIFT_NONESCAPABLE OtherView {
    OtherView(View v [[clang::lifetimebound]]) : member(v.member) {}
    OtherView(const OtherView&) = default;
private:
    const int *member;
};

struct Owner {
    int data;

    View handOutView() const [[clang::lifetimebound]] {
        return View(&data);
    }

    View handOutView2(View v) const [[clang::lifetimebound]] {
        return View(&data);
    }
};

Owner makeOwner() {
    return Owner{42};
}

View getView(const Owner& owner [[clang::lifetimebound]]) {
    return View(&owner.data);
}

View getViewFromFirst(const Owner& owner [[clang::lifetimebound]], const Owner& owner2) {
    return View(&owner.data);
}

bool coinFlip;

View getViewFromEither(const Owner& owner [[clang::lifetimebound]], const Owner& owner2 [[clang::lifetimebound]]) {
    if (coinFlip)
        return View(&owner.data);
    else
        return View(&owner2.data);
}

View getViewFromEither(View view1 [[clang::lifetimebound]], View view2 [[clang::lifetimebound]]) {
    if (coinFlip)
        return view1;
    else
        return view2;
}

struct SWIFT_NONESCAPABLE TestAnnotationTranslation {
    TestAnnotationTranslation() : member(nullptr) {}
    TestAnnotationTranslation(const int *p [[clang::lifetimebound]]) : member(p) {}
    TestAnnotationTranslation(const TestAnnotationTranslation& other [[clang::lifetimebound]]) = default;
private:
    const int *member;
};

View returnsImmortal() SWIFT_RETURNS_INDEPENDENT_VALUE {
    return View();
}

void copyView(View view1 [[clang::lifetime_capture_by(view2)]], View &view2) {
    view2 = view1;
}

// A reference parameter annotated with 'lifetime_capture_by' means the callee
// may store the address of the referent into the capturing parameter, so it
// must be imported as a scoped ('borrow') dependency rather than a 'copy'.
// This holds regardless of whether the referent is escapable.

// Escapable referent: captures the address of 'owner'.
void captureOwnerRef(View &out, const Owner &owner [[clang::lifetime_capture_by(out)]]) {
    out = View(&owner.data);
}

struct SWIFT_NONESCAPABLE ViewRef {
    const View *ref = nullptr;
};

// Nonescapable referent: captures the address of 'v'.
void captureViewRef(ViewRef &out, const View &v [[clang::lifetime_capture_by(out)]]) {
    out.ref = &v;
}

struct SWIFT_NONESCAPABLE CaptureView {
    CaptureView() : view(nullptr) {}
    CaptureView(View p [[clang::lifetimebound]]) : view(p) {}

    void captureView(View v [[clang::lifetime_capture_by_this]]) {
        view = v;
    }

    void handOut(View &v) const [[clang::lifetime_capture_by(v)]] {
       v = view; 
    }

    // Several 'lifetime_capture_by' attributes on one parameter or on the
    // implicit object parameter: all of them apply.
    void captureIntoBoth(View &out, View v [[clang::lifetime_capture_by(out)]] [[clang::lifetime_capture_by_this]]) {
        out = v;
        view = v;
    }

    void handOutBoth(View &a, View &b) const [[clang::lifetime_capture_by(a)]] [[clang::lifetime_capture_by(b)]] {
        a = view;
        b = view;
    }

    View view;
};

// The ignored 'global' capture comes first and must not hide the 'out' one.
void captureGlobalAndOut(View v [[clang::lifetime_capture_by_global]] [[clang::lifetime_capture_by(out)]], View &out) {
    out = v;
}

// Every 'inout' non-Escapable parameter and mutating 'self' keeps its prior
// dependencies, not just the capture targets.
void captureIntoFirst(View &a, View &b, View v [[clang::lifetime_capture_by(a)]]) {
    a = v;
}

View viewAndInout(View &io, const Owner &o [[clang::lifetimebound]]) {
    return View(&o.data);
}

struct SWIFT_NONESCAPABLE MoreCaptures {
    MoreCaptures(View v [[clang::lifetime_capture_by_this]]) : view(v) {}

    static void staticCapture(View &out, View v [[clang::lifetime_capture_by(out)]]) {
        out = v;
    }

    View mutatingView(const Owner &o [[clang::lifetimebound]]) {
        return View(&o.data);
    }

    View view;
};

CaptureView getCaptureView(const Owner& owner [[clang::lifetimebound]]) {
    return CaptureView(View{&owner.data});
}

struct SWIFT_NONESCAPABLE AggregateView {
    const int *member;
};

struct SWIFT_NONESCAPABLE ViewFromValue {
    ViewFromValue(Owner o [[clang::lifetimebound]]);
    const int *member;
};

struct SWIFT_NONESCAPABLE ViewFromFactory {
    static ViewFromFactory make(Owner o [[clang::lifetimebound]]) SWIFT_NAME(init(_:));
    const int *member;
};

// expected-warning@+2 {{the returned type 'ViewNoAnnotation' is annotated as non-'Escapable'; its lifetime dependencies must be annotated}}
struct SWIFT_NONESCAPABLE ViewNoAnnotation {
    ViewNoAnnotation(const Owner &o);
    const int *member;
};

namespace NS {
    View getView(const Owner& owner [[clang::lifetimebound]]) {
        return View(&owner.data);
    }
}

struct SWIFT_NONCOPYABLE SWIFT_NONESCAPABLE MoveOnly {
    MoveOnly();
    MoveOnly(const MoveOnly& other) = delete;
    MoveOnly& operator=(const MoveOnly&) = delete;
    MoveOnly(MoveOnly&& other) = default;
    MoveOnly& operator=(MoveOnly&& other) = default;
    ~MoveOnly();

private:
    int *i;
};

MoveOnly moveOnlyId(const MoveOnly& p [[clang::lifetimebound]]);

namespace rdar153081347 {
namespace Detail {
template<typename T>
class SWIFT_NONESCAPABLE Span {
public:
   constexpr Span() = default;
   constexpr Span(T* p [[clang::lifetimebound]], unsigned long s) : m_ptr(p), m_size(s) {}

   template<unsigned long size>
   constexpr Span(T (&a)[size]) : m_ptr(a), m_size(size) {}
protected:
  T* m_ptr { nullptr };
  unsigned long m_size { 0 };
};
} // namespace Detail

template <typename T>
class SWIFT_NONESCAPABLE Span : public Detail::Span<T> {
public:
  using Detail::Span<T>::Span;

  constexpr Span() = default;

  constexpr T const* data() const { return this->m_ptr; }
  constexpr T* data() { return this->m_ptr; }

  constexpr unsigned long size() const { return this->m_size; }

};

template<typename T>
using ReadonlySpan = Span<T const>;

using ReadonlyBytes = ReadonlySpan<unsigned char>;
using Bytes = Span<unsigned char>;
} // namespace rdar153081347

struct SWIFT_NONESCAPABLE NonEscapable {
    const int *p;
};

template<typename T>
struct HasAnonUnion {
    union {
        int known;
        T unknown;
    };
};

template<typename T>
struct HasAnonStruct {
    struct {
        int known;
        T unknown;
    };
};

template<typename T>
struct SWIFT_NONESCAPABLE NonEscapableHasAnonUnion {
    union {
        int known;
        T unknown;
    };
};

using HasAnonUnionNonEscapable = HasAnonUnion<NonEscapable>;
using HasAnonStructNonEscapable = HasAnonStruct<NonEscapable>;
using NonEscapableHasAnonUnionNonEscapable = NonEscapableHasAnonUnion<NonEscapable>;

HasAnonUnionNonEscapable makeAnonUnionNonEscapable(const Owner &owner [[clang::lifetimebound]]) {
    HasAnonUnionNonEscapable result;
    result.unknown = {&owner.data};
    return result;
}

HasAnonStructNonEscapable makeAnonStructNonEscapable(const Owner &owner [[clang::lifetimebound]]) {
    return {1, &owner.data};
}

NonEscapableHasAnonUnionNonEscapable makeNonEscapableHasAnonUnionNonEscapable(
                                        const Owner &owner [[clang::lifetimebound]]) {
    NonEscapableHasAnonUnionNonEscapable result;
    result.unknown = {&owner.data};
    return result;
}

// Non-trivial owner: field access opens a formal access scope.
struct NonTrivialOwner {
    int data;
    NonTrivialOwner() : data(0) {}
    NonTrivialOwner(const NonTrivialOwner &other) : data(other.data) {}
    View handOutView() const [[clang::lifetimebound]] {
        return View(&data);
    }
};

// Capturing appends to what the target already refers to.
struct SWIFT_NONESCAPABLE OwnerRefs {
    OwnerRefs() : first(nullptr), second(nullptr) {}
    void append(const NonTrivialOwner &o [[clang::lifetime_capture_by_this]]) {
        (first ? second : first) = &o;
    }
    int sum() const {
        return (first ? first->data : 0) + (second ? second->data : 0);
    }
private:
    const NonTrivialOwner *first;
    const NonTrivialOwner *second;
};

void append(OwnerRefs &refs, const NonTrivialOwner &o [[clang::lifetime_capture_by(refs)]]) {
    refs.append(o);
}

// Transitive: a value type whose field is itself an owner.
struct OwnerBox {
    NonTrivialOwner field;
};

class SharedTrivialOwner {
public:
    Owner field;
} SWIFT_SHARED_REFERENCE(retainSharedTrivialOwner, releaseSharedTrivialOwner);
inline void retainSharedTrivialOwner(SharedTrivialOwner *) {}
inline void releaseSharedTrivialOwner(SharedTrivialOwner *) {}

class SharedOwner {
public:
    NonTrivialOwner field;
} SWIFT_SHARED_REFERENCE(retainSharedOwner, releaseSharedOwner);
inline void retainSharedOwner(SharedOwner *) {}
inline void releaseSharedOwner(SharedOwner *) {}

class SharedOwnerBox {
public:
    OwnerBox field;
} SWIFT_SHARED_REFERENCE(retainSharedOwnerBox, releaseSharedOwnerBox);
inline void retainSharedOwnerBox(SharedOwnerBox *) {}
inline void releaseSharedOwnerBox(SharedOwnerBox *) {}

struct NonTrivialByValue {
    int data;
    NonTrivialByValue(const NonTrivialByValue &o) : data(o.data) {}
    ~NonTrivialByValue() {}
};
View fromNonTrivialValue(NonTrivialByValue o [[clang::lifetimebound]]);
View fromTrivialValue(Owner o [[clang::lifetimebound]]);
View fromPointer(const int *p [[clang::lifetimebound]]);

View fromLvalueRefTrivialValue(Owner &o [[clang::lifetimebound]]);
View fromLvalueRefNonTrivialValue(NonTrivialByValue &o [[clang::lifetimebound]]);
View fromRvalueRefTrivialValue(Owner &&o [[clang::lifetimebound]]);
View fromRvalueRefNonTrivialValue(NonTrivialByValue &&o [[clang::lifetimebound]]);

struct SWIFT_NONESCAPABLE IndependentCtor {
    IndependentCtor(const Owner &o) SWIFT_RETURNS_INDEPENDENT_VALUE;
    const int *member;
};

// An independent result does not drop the captures into other targets.
View captureIndependent(View &out, View v [[clang::lifetime_capture_by(out)]]) SWIFT_RETURNS_INDEPENDENT_VALUE;
View captureOwnerIndependent(View &out, const Owner &o [[clang::lifetime_capture_by(out)]]) SWIFT_RETURNS_INDEPENDENT_VALUE;

struct SWIFT_NONESCAPABLE IndependentCaptures {
    IndependentCaptures(View v [[clang::lifetimebound]]) : view(v) {}
    View capture(View v [[clang::lifetime_capture_by_this]]) SWIFT_RETURNS_INDEPENDENT_VALUE;
    View view;
};

// A constructor that captures into the object it produces is not independent
// of what it captures.
struct SWIFT_NONESCAPABLE IndependentCapturingCtor {
    IndependentCapturingCtor(View v [[clang::lifetime_capture_by_this]]) SWIFT_RETURNS_INDEPENDENT_VALUE;
    View view;
};

struct SWIFT_NONESCAPABLE RefCapturingCtor {
    RefCapturingCtor(const Owner &o [[clang::lifetime_capture_by_this]]) : p(&o.data) {}
    const int *p;
};

// Variadic functions get a trailing 'CVarArg...' parameter with no Clang
// counterpart.
int openLike(const char *path, int flags, ...);
View viewOfVariadic(const int *p [[clang::lifetimebound]], ...);
struct VariadicOwner {
    View view(int n, ...) const [[clang::lifetimebound]];
};

// A function template is imported as a generic function, which Swift calls
// through a thunk around the specialization. A template parameter the signature
// does not mention becomes a trailing metatype parameter of the thunk.
template <typename T>
View viewOfTemplate(const Owner &o [[clang::lifetimebound]], T) {
    return View(&o.data);
}

struct TemplateOwner {
    int data;

    template <typename T>
    View view(T) const [[clang::lifetimebound]] { return View(&data); }

    template <typename T>
    View viewOfMetatype() const [[clang::lifetimebound]] { return View(&data); }

    // No 'self': the metatype parameter only shifts the result.
    template <typename T>
    static View staticViewOfMetatype(const Owner &o [[clang::lifetimebound]]) {
        return View(&o.data);
    }
};

// A capture into 'self' is a dependence whose target is shifted too.
struct SWIFT_NONESCAPABLE TemplateCapture {
    TemplateCapture(View v [[clang::lifetimebound]]) : view(v) {}

    template <typename T>
    void captureOfMetatype(View v [[clang::lifetime_capture_by_this]]) {
        view = v;
    }

    View view;
};

template <typename E>
struct ClassTemplateOwner {
    int data;

    template <typename T>
    View view(T) const [[clang::lifetimebound]] { return View(&data); }
};
using IntClassTemplateOwner = ClassTemplateOwner<int>;

// Called with 'Int', so Swift replaces the specialization with one taking and
// returning 'Int', which keeps the capture.
struct SWIFT_NONESCAPABLE TemplateCapturer {
    TemplateCapturer() {}
    View view;
};
template <typename T>
T captureIntoAndReturn(View v [[clang::lifetime_capture_by(c)]],
                       TemplateCapturer &c, T t) {
    c.view = v;
    return t;
}

struct SWIFT_NONESCAPABLE TemplateCtorView {
    template <typename T>
    TemplateCtorView(const T &t [[clang::lifetimebound]]) : p(nullptr) {}
    TemplateCtorView(const TemplateCtorView &) = default;
    const int *p;
};

// A call to a function template is type checked against the primary template,
// so that needs the annotations; see explicit_specialization.swift. The
// explicit specialization that is called keeps the ones it inherits from the
// primary and adds its own.
template <typename T>
View viewFromPrimary(const Owner &o [[clang::lifetimebound]], T) {
    return View(&o.data);
}
template <> View viewFromPrimary<int>(const Owner &o, int);

template <typename T>
View viewFromEither(const Owner &a [[clang::lifetimebound]], const Owner &b,
                    T) {
    return View(&a.data);
}
template <>
View viewFromEither<int>(const Owner &a,
                         const Owner &b [[clang::lifetimebound]], int);

// Constructors from C arrays have modern and legacy C array projections, whose
// lifetime dependencies the (asserts-only) projection verifier compares. A
// dependency on an Escapable result is not recorded.
struct SWIFT_NONESCAPABLE ViewOfCArray {
    ViewOfCArray(const int (&arr [[clang::lifetimebound]])[2]) : p(arr) {}
    const int *p;
};
struct EscapableViewOfCArray {
    EscapableViewOfCArray(const int (&arr [[clang::lifetimebound]])[2])
        : p(arr) {}
    const int *p;
};
inline const int *firstOfCArray(const int (&arr [[clang::lifetimebound]])[2]) {
    return arr;
}

// CHECK: sil {{.*}}[clang makeOwner] {{.*}}: $@convention(c) () -> Owner
// CHECK: sil {{.*}}[clang getView] {{.*}} : $@convention(c) (@in_guaranteed Owner) -> @lifetime(borrow address 0) @owned View
// CHECK: sil {{.*}}[clang getViewFromFirst] {{.*}} : $@convention(c) (@in_guaranteed Owner, @in_guaranteed Owner) -> @lifetime(borrow address 0) @owned View
// CHECK: sil {{.*}}[clang getViewFromEither] {{.*}} : $@convention(c) (@in_guaranteed Owner, @in_guaranteed Owner) -> @lifetime(borrow address 0, borrow address 1) @owned View
// CHECK: sil {{.*}}[clang Owner.handOutView] {{.*}} : $@convention(cxx_method) (@in_guaranteed Owner) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK: sil {{.*}}[clang Owner.handOutView2] {{.*}} : $@convention(cxx_method) (View, @in_guaranteed Owner) -> @lifetime(borrow address_for_deps 1) @owned View
// CHECK: sil {{.*}}[clang getViewFromEither] {{.*}} : $@convention(c) (View, View) -> @lifetime(copy 0, copy 1) @owned View
// CHECK: sil {{.*}}[clang View.init] {{.*}} : $@convention(c) () -> @lifetime(immortal) @out View
// CHECK: sil {{.*}}[clang OtherView.init] {{.*}} : $@convention(c) (View) -> @lifetime(copy 0) @out OtherView
// CHECK: sil {{.*}}[clang returnsImmortal] {{.*}} : $@convention(c) () -> @lifetime(immortal) @owned View
// CHECK: sil {{.*}}[clang copyView] {{.*}} : $@convention(c) (View, @lifetime(copy 0, copy 1) @inout View) -> ()
// CHECK: sil {{.*}}[clang captureOwnerRef] {{.*}} : $@convention(c) (@lifetime(copy 0, borrow {{.*}}1) @inout View, @in_guaranteed Owner) -> ()
// CHECK: sil {{.*}}[clang captureViewRef] {{.*}} : $@convention(c) (@lifetime(copy 0, borrow {{.*}}1) @inout ViewRef, {{.*}}View) -> ()
// CHECK: sil {{.*}}[clang getCaptureView] {{.*}} : $@convention(c) (@in_guaranteed Owner) -> @lifetime(borrow address 0) @owned CaptureView
// CHECK: sil {{.*}}[clang CaptureView.captureView] {{.*}} : $@convention(cxx_method) (View, @lifetime(copy 0, copy 1) @inout CaptureView) -> ()
// CHECK: sil {{.*}}[clang CaptureView.handOut] {{.*}} : $@convention(cxx_method) (@lifetime(copy 0, copy 1) @inout View, @in_guaranteed CaptureView) -> ()
// CHECK: sil {{.*}}[clang CaptureView.captureIntoBoth] {{.*}} : $@convention(cxx_method) (@lifetime(copy 0, copy 1) @inout View, View, @lifetime(copy 1, copy 2) @inout CaptureView) -> ()
// CHECK: sil {{.*}}[clang CaptureView.handOutBoth] {{.*}} : $@convention(cxx_method) (@lifetime(copy 0, copy 2) @inout View, @lifetime(copy 1, copy 2) @inout View, @in_guaranteed CaptureView) -> ()
// CHECK: sil {{.*}}[clang captureGlobalAndOut] {{.*}} : $@convention(c) (View, @lifetime(copy 0, copy 1) @inout View) -> ()
// CHECK: sil {{.*}}[clang NS.getView] {{.*}} : $@convention(c) (@in_guaranteed Owner) -> @lifetime(borrow address 0) @owned View
// CHECK: sil {{.*}}[clang ViewFromValue.init] {{.*}} : $@convention(c) (Owner) -> @lifetime(immortal) @out ViewFromValue
// CHECK: sil {{.*}}[clang ViewFromFactory.init] {{.*}} : $@convention(c) (Owner) -> @lifetime(immortal) @owned ViewFromFactory
// CHECK: sil {{.*}}[clang moveOnlyId] {{.*}} : $@convention(c) (@in_guaranteed MoveOnly) -> @lifetime(borrow {{.*}}0) @out MoveOnly
// CHECK: sil {{.*}}[clang makeAnonUnionNonEscapable] {{.*}} : $@convention(c) (@in_guaranteed Owner) -> @lifetime(borrow address 0) @owned HasAnonUnion<NonEscapable>
// CHECK: sil {{.*}}[clang makeAnonStructNonEscapable] {{.*}} : $@convention(c) (@in_guaranteed Owner) -> @lifetime(borrow address 0) @owned HasAnonStruct<NonEscapable>
// CHECK: sil {{.*}}[clang makeNonEscapableHasAnonUnionNonEscapable] {{.*}} : $@convention(c) (@in_guaranteed Owner) -> @lifetime(borrow address 0) @owned NonEscapableHasAnonUnion<NonEscapable>
// CHECK: sil {{.*}}[clang fromNonTrivialValue] {{.*}} : $@convention(c) (@in{{(_cxx)?}} NonTrivialByValue) -> @lifetime(immortal) @owned View
// CHECK: sil {{.*}}[clang fromTrivialValue] {{.*}} : $@convention(c) (Owner) -> @lifetime(immortal) @owned View
// CHECK: sil {{.*}}[clang fromPointer] {{.*}} : $@convention(c) (Optional<UnsafePointer<Int32>>) -> @lifetime(immortal) @owned View
// CHECK: sil {{.*}}[clang fromLvalueRefTrivialValue] {{.*}} : $@convention(c) (@inout Owner) -> @lifetime(borrow address 0) @owned View
// CHECK: sil {{.*}}[clang fromLvalueRefNonTrivialValue] {{.*}} : $@convention(c) (@inout NonTrivialByValue) -> @lifetime(borrow address 0) @owned View
// CHECK: sil {{.*}}[clang fromRvalueRefTrivialValue] {{.*}} : $@convention(c) (@in{{(_cxx)?}} Owner) -> @lifetime(immortal) @owned View
// CHECK: sil {{.*}}[clang fromRvalueRefNonTrivialValue] {{.*}} : $@convention(c) (@in{{(_cxx)?}} NonTrivialByValue) -> @lifetime(immortal) @owned View
// CHECK: sil {{.*}}[clang IndependentCtor.init] {{.*}} : $@convention(c) (@in_guaranteed Owner) -> @lifetime(immortal) @out IndependentCtor
// CHECK: sil {{.*}}[clang captureIntoFirst] {{.*}} : $@convention(c) (@lifetime(copy 0, copy 2) @inout View, @lifetime(copy 1) @inout View, View) -> ()
// CHECK: sil {{.*}}[clang viewAndInout] {{.*}} : $@convention(c) (@lifetime(copy 0) @inout View, @in_guaranteed Owner) -> @lifetime(borrow address 1) @owned View
// CHECK: sil {{.*}}[clang MoreCaptures.init] {{.*}} : $@convention(c) (View) -> @lifetime(copy 0) @out MoreCaptures
// CHECK: sil {{.*}}[clang MoreCaptures.staticCapture] {{.*}} : $@convention(c) (@lifetime(copy 0, copy 1) @inout View, View) -> ()
// CHECK: sil {{.*}}[clang MoreCaptures.mutatingView] {{.*}} : $@convention(cxx_method) (@in_guaranteed Owner, @lifetime(copy 1) @inout MoreCaptures) -> @lifetime(borrow address 0) @owned View
// CHECK: sil {{.*}}[clang captureIndependent] {{.*}} : $@convention(c) (@lifetime(copy 0, copy 1) @inout View, View) -> @lifetime(immortal) @owned View
// CHECK: sil {{.*}}[clang captureOwnerIndependent] {{.*}} : $@convention(c) (@lifetime(copy 0, borrow {{.*}}1) @inout View, @in_guaranteed Owner) -> @lifetime(immortal) @owned View
// CHECK: sil {{.*}}[clang IndependentCaptures.capture] {{.*}} : $@convention(cxx_method) (View, @lifetime(copy 0, copy 1) @inout IndependentCaptures) -> @lifetime(immortal) @owned View
// CHECK: sil {{.*}}[clang IndependentCapturingCtor.init] {{.*}} : $@convention(c) (View) -> @lifetime(copy 0) @out IndependentCapturingCtor
// CHECK: sil {{.*}}[clang RefCapturingCtor.init] {{.*}} : $@convention(c) (@in_guaranteed Owner) -> @lifetime(borrow {{.*}}0) @out RefCapturingCtor
// CHECK: sil {{.*}}[clang viewOfTemplate] {{.*}} : $@convention(c) (@in_guaranteed Owner, Int32) -> @lifetime(borrow address 0) @owned View
// CHECK: sil {{.*}}[clang TemplateOwner.view] {{.*}} : $@convention(cxx_method) (Int32, @in_guaranteed TemplateOwner) -> @lifetime(borrow address_for_deps 1) @owned View
// The thunks that drop the metatype parameters shift the indices after them.
// CHECK: sil {{.*}}@$sSo13TemplateOwnerV14viewOfMetatype{{.*}} : $@convention(method) (@thin Int32.Type, @in_guaranteed TemplateOwner) -> @lifetime(borrow address 1) @owned View
// CHECK: sil {{.*}}@$sSo13TemplateOwnerV20staticViewOfMetatype{{.*}} : $@convention(method) (@in_guaranteed Owner, @thin Int32.Type, @thin TemplateOwner.Type) -> @lifetime(borrow address 0) @owned View
// CHECK: sil {{.*}}@$sSo15TemplateCaptureV17captureOfMetatype{{.*}} : $@convention(method) (@guaranteed View, @thin Int32.Type, @lifetime(copy 0, copy 2) @inout TemplateCapture) -> ()
// CHECK: sil {{.*}}[clang ClassTemplateOwner<CInt>.view] {{.*}} : $@convention(cxx_method) (Int32, @in_guaranteed ClassTemplateOwner<CInt>) -> @lifetime(borrow address_for_deps 1) @owned View
// CHECK: sil {{.*}}[clang captureIntoAndReturn] {{.*}} : $@convention(c) (View, @lifetime(copy 0, copy 1) @inout TemplateCapturer, Int) -> Int
// CHECK: sil {{.*}}[clang TemplateCtorView.init] {{.*}} : $@convention(c) (@in_guaranteed Owner) -> @lifetime(borrow address 0) @out TemplateCtorView
// An explicit specialization inherits the primary template's annotations.
// CHECK: sil {{.*}}[clang viewFromPrimary] {{.*}} : $@convention(c) (@in_guaranteed Owner, Int32) -> @lifetime(borrow address 0) @owned View
// CHECK: sil {{.*}}[clang viewFromEither] {{.*}} : $@convention(c) (@in_guaranteed Owner, @in_guaranteed Owner, Int32) -> @lifetime(borrow address 0, borrow address 1) @owned View
// CHECK: sil {{.*}}[clang ViewOfCArray.init] {{.*}} : $@convention(c) (@in_guaranteed (Int32, Int32)) -> @lifetime(borrow address 0) @out ViewOfCArray
// CHECK: sil {{.*}}[clang EscapableViewOfCArray.init] {{.*}} : $@convention(c) (@in_guaranteed (Int32, Int32)) -> @out EscapableViewOfCArray
// CHECK: sil {{.*}}[clang firstOfCArray] {{.*}} : $@convention(c) (@in_guaranteed (Int32, Int32)) -> Optional<UnsafePointer<Int32>>
// CHECK: sil {{.*}}[clang TemplateOwner.__swift_specializedThunk_{{.*}}viewOfMetatype{{.*}}] {{.*}} : $@convention(cxx_method) (@in_guaranteed TemplateOwner) -> @lifetime(borrow address_for_deps 0) @owned View
// CHECK: sil {{.*}}[clang TemplateOwner.__swift_specializedThunk_{{.*}}staticViewOfMetatype{{.*}}] {{.*}} : $@convention(c) (@in_guaranteed Owner) -> @lifetime(borrow address 0) @owned View
// CHECK: sil {{.*}}[clang TemplateCapture.__swift_specializedThunk_{{.*}}] {{.*}} : $@convention(cxx_method) (View, @lifetime(copy 0, copy 1) @inout TemplateCapture) -> ()

//--- test.swift

import Test

public func test() {
    let o = makeOwner()
    let o2 = makeOwner()
    var v1 = getView(o)
    let v2 = getViewFromFirst(o, o2)
    let _ = getViewFromEither(o, o2)
    let _ = o.handOutView()
    let _ = o.handOutView2(v1)
    let _ = getViewFromEither(v1, v2)
    let defaultView = View()
    let _ = OtherView(defaultView)
    let _ = returnsImmortal()
    copyView(v2, &v1)
    var out = View()
    captureOwnerRef(&out, o)
    var outRef = ViewRef()
    captureViewRef(&outRef, v1)
    var cv = getCaptureView(o)
    cv.captureView(v1)
    cv.handOut(&v1)
    cv.captureIntoBoth(&out, v1)
    cv.handOutBoth(&out, &v1)
    captureGlobalAndOut(v2, &out)
    var _ = NS.getView(o)
}

public func test2(_ x: AggregateView) {
    let _ = AggregateView(member: x.member)
}

public func test3(_ o: Owner) {
    let _ = unsafe ViewFromValue(o)
    let _ = unsafe ViewFromFactory(o)
}

func canImportMoveOnlyNonEscapable(_ x: borrowing MoveOnly) {
    let _ = moveOnlyId(x);
}

func testInheritedCtors(_ s: rdar153081347.Bytes) {}

func anonymousUnionsAndStructs(_ v: borrowing View) {
    let o = makeOwner()
    let _ = makeAnonUnionNonEscapable(o)
    let _ = makeAnonStructNonEscapable(o)
    let _ = makeNonEscapableHasAnonUnionNonEscapable(o)
}

func byValueAndPointerLifetimebound(_ n: NonTrivialByValue, _ o: Owner,
                                    _ p: UnsafePointer<CInt>) {
    let _ = fromNonTrivialValue(n)
    let _ = fromTrivialValue(o)
    let _ = fromPointer(p)
}

func lvalueRefLifetimebound(_ o: inout Owner, _ n: inout NonTrivialByValue) {
    let _ = fromLvalueRefTrivialValue(&o)
    let _ = fromLvalueRefNonTrivialValue(&n)
}

func rvalueRefLifetimebound(_ o: consuming Owner, _ n: consuming NonTrivialByValue) {
    let _ = fromRvalueRefTrivialValue(consuming: o)
    let _ = fromRvalueRefNonTrivialValue(consuming: n)
}

func independentCtor(_ o: Owner) {
    let _ = IndependentCtor(o)
}

func moreCaptures(_ o: Owner, _ v: View) {
    var a = View()
    var b = View()
    captureIntoFirst(&a, &b, v)
    let _ = viewAndInout(&a, o)
    var mc = MoreCaptures(v)
    MoreCaptures.staticCapture(&a, v)
    let _ = mc.mutatingView(o)
}

func independentCaptures(_ o: Owner, _ v: View) {
    var out = View()
    let _ = captureIndependent(&out, v)
    let _ = captureOwnerIndependent(&out, o)
    var ic = IndependentCaptures(v)
    let _ = ic.capture(v)
    let _ = IndependentCapturingCtor(v)
    let _ = RefCapturingCtor(o)
}

func templates(_ o: Owner, _ t: TemplateOwner, _ v: View,
               _ c: IntClassTemplateOwner) {
    let _ = viewOfTemplate(o, CInt(0))
    let _ = t.view(CInt(0))
    let _ = t.viewOfMetatype(T: CInt.self)
    let _ = TemplateOwner.staticViewOfMetatype(o, T: CInt.self)
    var tc = TemplateCapture(v)
    tc.captureOfMetatype(v, T: CInt.self)
    let _ = c.view(CInt(0))
    var capturer = TemplateCapturer()
    let _ = captureIntoAndReturn(v, &capturer, 1)
    let _ = TemplateCtorView(o)
}

func explicitSpecializations(_ o: Owner, _ o2: Owner) {
    let _ = viewFromPrimary(o, CInt(0))
    let _ = viewFromEither(o, o2, CInt(0))
}

func cArrays(_ a: (CInt, CInt)) {
    let _ = ViewOfCArray(a)
    let _ = EscapableViewOfCArray(a)
    let _ = firstOfCArray(a)
}

//--- escaping_scopes.swift

import Test

var globalOwner = makeOwner()

struct Wrapper { var o: Owner }
var globalWrapper = Wrapper(o: makeOwner())

@_lifetime(immortal)
func viaMethod() -> View {
  return globalOwner.handOutView()
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalOwner'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(immortal)
func viaFreeFunc() -> View {
  return getView(globalOwner)
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalOwner'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// An unannotated constructor's dependency is inferred, and it is a real borrow
// of the parameter rather than an immortal lifetime.
@_lifetime(immortal)
func viaUnannotatedCtor() -> ViewNoAnnotation {
  return ViewNoAnnotation(globalOwner)
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalOwner'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(immortal)
func viaFieldMethod() -> View {
  return globalWrapper.o.handOutView()
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalWrapper'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(immortal)
func viaFieldFreeFunc() -> View {
  return getView(globalWrapper.o)
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalWrapper'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// A value that captured a reference to a local via 'lifetime_capture_by' must
// not outlive that local.
@_lifetime(immortal)
func captureEscapesLocal() -> View {
  var out = View()
  // expected-error @-1 {{lifetime-dependent variable 'out' escapes its scope}}
  do {
    let o = makeOwner()
    // expected-note @-1 {{it depends on the lifetime of variable 'o'}}
    captureOwnerRef(&out, o)
  }
  return out
  // expected-note @-1 {{this use causes the lifetime-dependent value to escape}}
}

// A later capture must not erase the dependence on an earlier one.
func captureByAppendsFree() -> CInt {
  let long = NonTrivialOwner()
  var refs = OwnerRefs()
  // expected-error @-1 {{lifetime-dependent variable 'refs' escapes its scope}}
  do {
    let short = NonTrivialOwner()
    // expected-note @-1 {{it depends on the lifetime of variable 'short'}}
    append(&refs, short)
    append(&refs, long)
  }
  return refs.sum()
  // expected-note @-1 {{this use of the lifetime-dependent value is out of scope}}
}

func captureByThisAppends() -> CInt {
  let long = NonTrivialOwner()
  var refs = OwnerRefs()
  // expected-error @-1 {{lifetime-dependent variable 'refs' escapes its scope}}
  do {
    let short = NonTrivialOwner()
    // expected-note @-1 {{it depends on the lifetime of variable 'short'}}
    refs.append(short)
    refs.append(long)
  }
  return refs.sum()
  // expected-note @-1 {{this use of the lifetime-dependent value is out of scope}}
}

func captureByValueAppends(_ v: View) {
  var cv = CaptureView()
  // expected-error @-1 {{lifetime-dependent variable 'cv' escapes its scope}}
  do {
    let short = NonTrivialOwner()
    // expected-note @-1 {{it depends on the lifetime of variable 'short'}}
    cv.captureView(short.handOutView())
    cv.captureView(v)
  }
  var out = View()
  cv.handOut(&out)
  // expected-note @-1 {{this use of the lifetime-dependent value is out of scope}}
}

func inoutNonTargetKeepsDependence(_ v: View) {
  var a = View()
  var b = View()
  // expected-error @-1 {{lifetime-dependent variable 'b' escapes its scope}}
  do {
    let short = NonTrivialOwner()
    // expected-note @-1 {{it depends on the lifetime of variable 'short'}}
    b = short.handOutView()
    captureIntoFirst(&a, &b, v)
  }
  captureIntoFirst(&a, &b, v)
  // expected-note @-1 {{this use of the lifetime-dependent value is out of scope}}
}

func staticCaptureAppends(_ v: View) {
  var out = View()
  // expected-error @-1 {{lifetime-dependent variable 'out' escapes its scope}}
  do {
    let short = NonTrivialOwner()
    // expected-note @-1 {{it depends on the lifetime of variable 'short'}}
    MoreCaptures.staticCapture(&out, short.handOutView())
    MoreCaptures.staticCapture(&out, v)
  }
  MoreCaptures.staticCapture(&out, v)
  // expected-note @-1 {{this use of the lifetime-dependent value is out of scope}}
}

// Capturing values that are all still alive is fine.
func captureLongLived() -> CInt {
  let first = NonTrivialOwner()
  let second = NonTrivialOwner()
  var refs = OwnerRefs()
  append(&refs, first)
  refs.append(second)
  return refs.sum()
}

final class SwiftBoxTrivial { var field = Owner(data: 0) }
final class SwiftBoxOwner { var field = NonTrivialOwner() }
final class SwiftBoxNested { var field = OwnerBox() }

// Foreign reference type base, trivial field.
@available(SwiftStdlib 5.8, *)
@_lifetime(borrow x)
func frtTrivialField(x: SharedTrivialOwner) -> View {
  return x.field.handOutView()
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'field'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// Foreign reference type base, non-trivial field.
@available(SwiftStdlib 5.8, *)
@_lifetime(borrow x)
func frtField(x: SharedOwner) -> View {
  return x.field.handOutView()
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'field'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// Foreign reference type base, transitive field access.
@available(SwiftStdlib 5.8, *)
@_lifetime(borrow x)
func frtTransitiveField(x: SharedOwnerBox) -> View {
  return x.field.field.handOutView()
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'field'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// Swift class base, trivial field.
@_lifetime(borrow b)
func classTrivialField(b: SwiftBoxTrivial) -> View {
  return b.field.handOutView()
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'field'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// Swift class base, non-trivial field.
@_lifetime(borrow b)
func classField(b: SwiftBoxOwner) -> View {
  return b.field.handOutView()
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'field'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// Swift class base, transitive field access.
@_lifetime(borrow b)
func classTransitiveField(b: SwiftBoxNested) -> View {
  return b.field.field.handOutView()
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'field'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// An independent result depends on nothing, so it may outlive the access to the
// owner it was built from.
@_lifetime(immortal)
func independentCtorEscapes() -> IndependentCtor {
  return IndependentCtor(globalOwner)
}

// Without the annotation the same escape is an error: the dependency Swift
// infers ties the result to the owner.
@_lifetime(immortal)
func inferredCtorEscapes() -> ViewNoAnnotation {
  return ViewNoAnnotation(globalOwner)
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalOwner'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// The independent result may escape, but what was captured alongside it still
// may not.
@_lifetime(immortal)
func independentResultEscapes() -> View {
  var out = View()
  return captureOwnerIndependent(&out, globalOwner)
}

@_lifetime(immortal)
func independentCaptureEscapesLocal() -> View {
  var out = View()
  // expected-error @-1 {{lifetime-dependent variable 'out' escapes its scope}}
  do {
    let o = makeOwner()
    // expected-note @-1 {{it depends on the lifetime of variable 'o'}}
    let _ = captureOwnerIndependent(&out, o)
  }
  return out
  // expected-note @-1 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(immortal)
func independentCtorCaptureEscapes() -> IndependentCapturingCtor {
  return IndependentCapturingCtor(globalOwner.handOutView())
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalOwner'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

var globalTemplateOwner = TemplateOwner(data: 0)

@_lifetime(immortal)
func viaFunctionTemplate() -> View {
  return viewOfTemplate(globalOwner, CInt(0))
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalOwner'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(immortal)
func viaMethodTemplate() -> View {
  return globalTemplateOwner.view(CInt(0))
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalTemplateOwner'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(immortal)
func viaMethodTemplateWithMetatype() -> View {
  return globalTemplateOwner.viewOfMetatype(T: CInt.self)
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalTemplateOwner'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(immortal)
func viaConstructorTemplate() -> TemplateCtorView {
  return TemplateCtorView(globalOwner)
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalOwner'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// Only the explicit specialization makes the result depend on its second
// argument.
@_lifetime(borrow x)
func viaExplicitSpecialization(_ x: borrowing Owner) -> View {
  return viewFromEither(x, globalOwner, CInt(0))
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalOwner'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// An unapplied reference to a C++ constructor keeps its dependencies.
@_lifetime(borrow o)
func viaUnappliedConstructor(_ o: borrowing Owner) -> RefCapturingCtor {
  let makeView = RefCapturingCtor.init
  return makeView(o)
}

@_lifetime(immortal)
func viaUnappliedConstructorEscapes() -> RefCapturingCtor {
  let makeView = RefCapturingCtor.init
  return makeView(globalOwner)
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-2 {{it depends on this scoped access to variable 'globalOwner'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

//--- variadic.swift

import Test

func variadics(_ o: VariadicOwner) {
  _ = openLike // expected-error {{'openLike' is unavailable: Variadic function is unavailable}}
  _ = viewOfVariadic // expected-error {{'viewOfVariadic' is unavailable: Variadic function is unavailable}}
  _ = o.view // expected-error {{'view' is unavailable: Variadic function is unavailable}}
}
