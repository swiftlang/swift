#ifndef TEST_INTEROP_CXX_VALUE_WITNESS_TABLE_INPUTS_CUSTOM_DESTRUCTORS_TRIVIAL_ABI_H
#define TEST_INTEROP_CXX_VALUE_WITNESS_TABLE_INPUTS_CUSTOM_DESTRUCTORS_TRIVIAL_ABI_H

// Small C++ classes with a trivial copy constructor and a non-trivial
// destructor. The MSVC ABI passes them in registers and destroys by-value
// parameters of them in the callee.
// https://github.com/swiftlang/swift/issues/67288

// NOTE: use printf (not std::cout) so that the executable test does not depend
// on the C++ dynamic initializers of iostreams.
#include <cstdio>

inline void observe(int value) { printf("observe(%d)\n", value); }

// 4 bytes: passed in a single register.
struct TrivialAbiUserDtor {
  int value = 111;
  TrivialAbiUserDtor() = default;
  explicit TrivialAbiUserDtor(int value) : value(value) {}
  ~TrivialAbiUserDtor() { printf("~TrivialAbiUserDtor(%d)\n", value); }
};

// The implicit destructor of this class calls the destructor of its field.
struct TrivialAbiImplicitDtor {
  TrivialAbiUserDtor member;
};

// A class that inherits a protected destructor.
struct TrivialAbiProtectedDtorBase {
  int fromBase = 111;

protected:
  ~TrivialAbiProtectedDtorBase() {
    printf("~TrivialAbiProtectedDtorBase(%d)\n", fromBase);
  }
};

// 8 bytes: still passed in a single register.
struct TrivialAbiInheritsProtectedDtor : TrivialAbiProtectedDtorBase {
  int inDerived = 222;
};

// Two fields, which Swift must not copy or destroy separately.
struct TrivialAbiTwoFields {
  int first;
  int second;
  TrivialAbiTwoFields(int first, int second) : first(first), second(second) {}
  ~TrivialAbiTwoFields() {
    printf("~TrivialAbiTwoFields(%d, %d)\n", first, second);
  }
};

// An aggregate with a user-provided destructor, which gets a memberwise
// initializer in Swift.
struct TrivialAbiAggregate {
  TrivialAbiUserDtor member;
  ~TrivialAbiAggregate() { printf("~TrivialAbiAggregate(%d)\n", member.value); }
};

// The MSVC ABI destroys a by-value parameter with a non-trivial destructor in
// the callee.
inline void takeTrivialAbiParamByValue(TrivialAbiUserDtor param) {
  printf("takeByValue(%d)\n", param.value);
}

#endif
