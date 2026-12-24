// Fields that FlagSet::Field's static assertions reject.

// RUN: %target-clangxx -std=c++17 -fsyntax-only -Xclang -verify \
// RUN:   -I %swift_src_root/include %s

#include "swift/Basic/FlagSet.h"
#include <cstdint>

enum class Color : uint8_t { Red, Last = Red };

struct Flags : swift::FlagSet<uint16_t> {
  // expected-error@swift/Basic/FlagSet.h:* {{zero width field}}
  struct ZeroWidth : Field<0, 0> {}; // expected-note {{in instantiation of template class}}

  // expected-error@swift/Basic/FlagSet.h:* {{field larger than storage}}
  // expected-note@swift/Basic/FlagSet.h:* {{expression evaluates to '18 <= 16'}}
  struct PastStorage : Field<10, 8, unsigned> {}; // expected-note {{in instantiation of template class}}

  // expected-error@swift/Basic/FlagSet.h:* {{enum fields need an explicit MaxValue}}
  struct EnumWithoutMax : Field<0, 2, Color> {}; // expected-note {{in instantiation of template class}}

  // expected-error@swift/Basic/FlagSet.h:* {{MaxValue cannot be represented in BitWidth}}
  // expected-note@swift/Basic/FlagSet.h:* {{expression evaluates to '4 <= 3'}}
  struct MaxTooBig : Field<0, 2, unsigned, 4> {}; // expected-note {{in instantiation of template class}}
};
