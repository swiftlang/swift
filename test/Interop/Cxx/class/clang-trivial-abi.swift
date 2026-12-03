// RUN: rm -rf %t
// RUN: split-file %s %t

// RUN: %target-swift-ide-test -print-module -module-to-print=Test -I %t/Inputs -source-filename=x -enable-experimental-cxx-interop | %FileCheck %s
// RUN: %target-swift-frontend -typecheck -I %t/Inputs  %t/test.swift  -enable-experimental-cxx-interop -verify -verify-ignore-unrelated

//--- Inputs/module.modulemap
module Test {
    header "test.h"
    requires cplusplus
}

//--- Inputs/test.h

class TrivialABIRecord {
    int x = 0;
public:
    TrivialABIRecord() {}
    ~TrivialABIRecord() {
    }
}
__attribute__((trivial_abi));

// CHECK: @available(*, unavailable, message: "C++ classes with `trivial_abi` Clang attribute are not yet available in Swift")
// CHECK-NEXT: struct TrivialABIRecord {

TrivialABIRecord makeRecord();
void takeRecord(TrivialABIRecord);
int takeConstRef(const TrivialABIRecord &);

// Pointers don't copy or destroy their pointee.
TrivialABIRecord *makeRecordPtr();
const TrivialABIRecord &getRecordRef();

// Nor do C function pointers copy their parameters or results.
struct Callback {
    void (*fn)(TrivialABIRecord);
};
Callback makeCallback();

// Members that are trivial for calls let these be passed in registers too, so
// Swift copies them bytewise, including the field.
struct HoldsRecord {
    TrivialABIRecord r;
};
HoldsRecord makeHoldsRecord();

struct DerivedRecord : TrivialABIRecord {};
DerivedRecord makeDerivedRecord();

template <typename T>
class __attribute__((trivial_abi)) Ptr {
    T *p;
public:
    Ptr(const Ptr &other) : p(other.p) {}
    ~Ptr() {}
};
using IntPtr = Ptr<int>;
IntPtr makeIntPtr();

// A trivial record is copied correctly bytewise, attribute or not.
struct __attribute__((trivial_abi)) TrivialOnly {
    int x;
};
TrivialOnly makeTrivialOnly();

//--- test.swift

import Test

func test() {
    let _ = TrivialABIRecord() // expected-error{{'TrivialABIRecord' is unavailable: C++ classes with `trivial_abi` Clang attribute are not yet available in Swift}}
                               // expected-error@-1 {{type 'TrivialABIRecord.Type' cannot be used because it contains C++ type 'TrivialABIRecord', whose 'trivial_abi' attribute is not supported}}
}

// MARK: Rejected

func result() {
    let r = makeRecord() // expected-error {{type '() -> TrivialABIRecord' cannot be used because it contains C++ type 'TrivialABIRecord'}}
    let r2 = r
    _ = (r, r2)
}

func argument() {
    takeRecord(makeRecord()) // expected-error {{contains C++ type 'TrivialABIRecord'}}
}

func functionValue() {
    let f = takeRecord // expected-error {{contains C++ type 'TrivialABIRecord'}}
    _ = f
}

func pointee() -> CInt {
    takeConstRef(makeRecordPtr().pointee) // expected-error {{contains C++ type 'TrivialABIRecord'}}
}

func field() {
    let h = makeHoldsRecord() // expected-error {{type '() -> HoldsRecord' cannot be used because it contains C++ type 'TrivialABIRecord'}}
    let h2 = h
    _ = (h, h2)
}

// Fields of base classes count as fields of the derived record.
func base() {
    let d = makeDerivedRecord() // expected-error {{type '() -> DerivedRecord' cannot be used because it contains C++ type 'TrivialABIRecord'}}
    let d2 = d
    _ = (d, d2)
}

func template() {
    let p = makeIntPtr() // expected-error {{whose 'trivial_abi' attribute is not supported}}
    let p2 = p
    _ = (p, p2)
}

func generic() {
    let a: [Any] = [makeIntPtr()] // expected-error {{whose 'trivial_abi' attribute is not supported}}
    _ = a
}

struct Wrapper {
    var h: HoldsRecord // expected-error {{type 'HoldsRecord' cannot be used because it contains C++ type 'TrivialABIRecord'}}
}

// MARK: Allowed

func pointer() {
    let p = makeRecordPtr()
    let p2 = p
    _ = (p, p2)
}

func constReference() {
    let r = getRecordRef()
    _ = r
}

func cFunctionPointer() {
    let c = makeCallback()
    let c2 = c
    _ = (c, c2)
}

func trivialOnly() {
    let t = makeTrivialOnly()
    let t2 = t
    _ = (t, t2)
}
