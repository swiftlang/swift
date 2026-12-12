#ifndef TEST_INTEROP_CXX_CXX_IMPL_ADDRESSABLE_H
#define TEST_INTEROP_CXX_CXX_IMPL_ADDRESSABLE_H

// A trivially copyable class whose const methods are implemented in Swift.

struct Widget {
  int value;

  bool passesSelf() const;                 // isCurrent(*this)
  bool callsMember() const;                // isThisCurrent()
  bool passesParam(const Widget &w) const; // isCurrent(w)
  bool passesParamSendable(const Widget &w, void (*f)()) const; // same
  const int *valuePtr() const [[clang::lifetimebound]]; // addressOf(value)
  int readAcross() const; // value * 1000 + value after reenter()
  int readParamAcross(const Widget &w) const; // same with w.value

  bool isThisCurrent() const; // this == current
};

// Implemented in C++. `current` is the caller's object.
bool isCurrent(const Widget &w);                             // &w == current
const int *addressOf(const int &x [[clang::lifetimebound]]); // &x
void reenter(); // current->value = 100

#endif // TEST_INTEROP_CXX_CXX_IMPL_ADDRESSABLE_H
