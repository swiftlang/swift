#ifndef TEST_INTEROP_CXX_CXX_IMPL_TRIVIAL_ABI_H
#define TEST_INTEROP_CXX_CXX_IMPL_TRIVIAL_ABI_H

// A class with the trivial_abi attribute, which C++ passes and returns in
// registers even though it has a user-provided copy constructor and
// destructor. It is 8 bytes, so that it fits in a single 64-bit register.
struct __attribute__((trivial_abi)) TrivialABIPair {
  int first;
  int second;
  TrivialABIPair(int first, int second);
  TrivialABIPair(const TrivialABIPair &other);
  ~TrivialABIPair();
};

int takesPair(TrivialABIPair pair);
TrivialABIPair returnsPair(int value);

struct PairBox {
  int base;
  int take(TrivialABIPair pair) const;
  TrivialABIPair produce() const;
};

#endif
