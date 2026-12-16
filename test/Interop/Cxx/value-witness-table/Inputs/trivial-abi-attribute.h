#ifndef TEST_INTEROP_CXX_VALUE_WITNESS_TABLE_INPUTS_TRIVIAL_ABI_ATTRIBUTE_H
#define TEST_INTEROP_CXX_VALUE_WITNESS_TABLE_INPUTS_TRIVIAL_ABI_ATTRIBUTE_H

// C++ classes with the trivial_abi attribute, which C++ passes in registers
// even though they have non-trivial special member functions.

// NOTE: use printf (not std::cout) so that the executable test does not depend
// on the C++ dynamic initializers of iostreams.
#include <cstdio>

inline void observe(int value) { printf("observe(%d)\n", value); }

// The copy constructor increments the value, so that the output shows which
// value is a copy of which.
struct __attribute__((trivial_abi)) TrivialABICopyable {
  int value;
  explicit TrivialABICopyable(int value) : value(value) {}
  TrivialABICopyable(const TrivialABICopyable &other) : value(other.value + 1) {
    printf("copy(%d -> %d)\n", other.value, value);
  }
  ~TrivialABICopyable() { printf("~TrivialABICopyable(%d)\n", value); }
};

// A by-value parameter of a trivial_abi class is destroyed in the callee.
inline void takeCopyableByValue(TrivialABICopyable param) {
  printf("takeCopyableByValue(%d)\n", param.value);
}

inline TrivialABICopyable returnCopyableByValue(int value) {
  return TrivialABICopyable(value);
}

// Calls back into Swift, which receives the argument in a register and
// destroys it.
inline void callWithCopyable(void (*_Nonnull callback)(TrivialABICopyable)) {
  callback(TrivialABICopyable(20));
}

// Calls back into Swift, which returns the result in a register.
inline int callCopyableProducer(TrivialABICopyable (*_Nonnull producer)()) {
  TrivialABICopyable result = producer();
  return result.value;
}

struct __attribute__((trivial_abi)) TrivialABIMoveOnly {
  int value;
  explicit TrivialABIMoveOnly(int value) : value(value) {}
  TrivialABIMoveOnly(const TrivialABIMoveOnly &) = delete;
  TrivialABIMoveOnly(TrivialABIMoveOnly &&other) : value(other.value) {
    other.value = -1;
  }
  ~TrivialABIMoveOnly() { printf("~TrivialABIMoveOnly(%d)\n", value); }
};

inline void takeMoveOnlyByValue(TrivialABIMoveOnly param) {
  printf("takeMoveOnlyByValue(%d)\n", param.value);
}

// C++ passes a class that derives from a trivial_abi class in registers too.
// Swift must copy and destroy it with the base's copy constructor and
// destructor.
struct DerivesFromTrivialABI : TrivialABICopyable {
  int extra = 0;
  explicit DerivesFromTrivialABI(int value) : TrivialABICopyable(value) {}
};

// 8 bytes, so that it is passed and returned in a single 64-bit register.
struct __attribute__((trivial_abi)) TrivialABIPair {
  int first;
  int second;
  TrivialABIPair(int first, int second) : first(first), second(second) {}
  TrivialABIPair(const TrivialABIPair &other)
      : first(other.first), second(other.second) {}
  ~TrivialABIPair() {}
};

void takePairByValue(TrivialABIPair pair);
TrivialABIPair returnPairByValue();

void takePairCallback(void (*_Nonnull callback)(TrivialABIPair));
void takePairProducer(TrivialABIPair (*_Nonnull producer)());

#endif
