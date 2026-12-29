#pragma once

template <typename T>
struct Box {
  T value;
};

template <typename T>
struct EmptyBox {};

struct HasMembers {
  int x;
  int y;
  float f;
  int method();
  int method(int);
  int constMethod() const;
};

int globalInt = 0;
int globalFunc(int);

// Pointers to data members.
using BoxIntMemberPtr = Box<int HasMembers::*>;
using BoxFloatMemberPtr = Box<float HasMembers::*>;
using BoxConstIntMemberPtr = Box<const int HasMembers::*>;
using BoxIntBoxMemberPtr = Box<int Box<int>::*>;

// Pointers to member functions.
using BoxMethodPtr = Box<int (HasMembers::*)()>;
using BoxMethodWithArgPtr = Box<int (HasMembers::*)(int)>;
using BoxConstMethodPtr = Box<int (HasMembers::*)() const>;
using BoxVolatileMethodPtr = Box<int (HasMembers::*)() volatile>;
using BoxLRefMethodPtr = Box<int (HasMembers::*)() &>;
using BoxRRefMethodPtr = Box<int (HasMembers::*)() &&>;
using BoxConstLRefMethodPtr = Box<int (HasMembers::*)() const &>;
using BoxNoexceptMethodPtr = Box<int (HasMembers::*)() noexcept>;

// Function types.
using EmptyBoxFunc = EmptyBox<void(int)>;
using EmptyBoxNoexceptFunc = EmptyBox<void(int) noexcept>;
using EmptyBoxVariadicFunc = EmptyBox<void(int, ...)>;
using EmptyBoxVariadicOnlyFunc = EmptyBox<void(...)>;

// Blocks.
using BoxBlock = Box<void (^)(int)>;
using BoxBlockReturningInt = Box<int (^)()>;

// Atomics.
using BoxAtomicInt = Box<_Atomic(int)>;
using BoxAtomicLong = Box<_Atomic(long)>;

// Non-type template arguments referring to declarations.
template <int HasMembers::*P>
struct DataMemberTag {};
using TagX = DataMemberTag<&HasMembers::x>;
using TagY = DataMemberTag<&HasMembers::y>;
using TagNull = DataMemberTag<nullptr>;

template <int (HasMembers::*P)()>
struct MethodTag {};
using TagMethod = MethodTag<&HasMembers::method>;

template <int (HasMembers::*P)(int)>
struct MethodWithArgTag {};
using TagMethodWithArg = MethodWithArgTag<&HasMembers::method>;

template <auto P>
struct AutoTag {};
using AutoTagGlobalPtr = AutoTag<&globalInt>;
using AutoTagGlobalFunc = AutoTag<&globalFunc>;
using AutoTagNullPtr = AutoTag<nullptr>;
using AutoTagNullIntPtr = AutoTag<(int *)nullptr>;
using AutoTagNullFloatPtr = AutoTag<(float *)nullptr>;

template <int &R>
struct RefTag {};
using RefTagGlobal = RefTag<globalInt>;
