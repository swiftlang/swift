// Executable end-to-end test: the Swift implementations of the const methods
// in addressable.h work on the caller's object, not a copy.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/addressable-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -module-name AddressableExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/addressable-execution-main.o \
// RUN:   %S/Inputs/addressable-execution.swift \
// RUN:   -Onone \
// RUN:   -o %t/addressable-execution-onone
// RUN: %target-codesign %t/addressable-execution-onone
// RUN: %target-run %t/addressable-execution-onone \
// RUN:   | %FileCheck %s --check-prefixes=CHECK,ONONE
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -module-name AddressableExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/addressable-execution-main.o \
// RUN:   %S/Inputs/addressable-execution.swift \
// RUN:   -O \
// RUN:   -o %t/addressable-execution-o
// RUN: %target-codesign %t/addressable-execution-o
// RUN: %target-run %t/addressable-execution-o | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxImplementation

// FIXME: With SIL opaque values, the reads after reenter() are stale.
// XFAIL: swift_test_mode_optimize_none_with_opaque_values

#include <stdio.h>

#include "addressable.h"

static Widget *current;
bool isCurrent(const Widget &w) { return &w == current; }
bool Widget::isThisCurrent() const { return this == current; }
const int *addressOf(const int &x) { return &x; }
void reenter() { current->value = 100; }

static const char *str(bool b) { return b ? "true" : "false"; }

int main() {
  Widget w{1};
  Widget other{0};
  current = &w;

  printf("passesSelf=%s\n", str(w.passesSelf()));
  // CHECK: passesSelf=true

  printf("callsMember=%s\n", str(w.callsMember()));
  // CHECK: callsMember=true

  printf("passesParam=%s\n", str(other.passesParam(w)));
  // CHECK: passesParam=true

  printf("passesParamSendable=%s\n",
         str(other.passesParamSendable(w, nullptr)));
  // CHECK: passesParamSendable=true

  printf("valuePtr=%s\n", str(w.valuePtr() == &w.value));
  // CHECK: valuePtr=true

  // At -O, the reads after reenter() are stale (rdar://192181049).

  w.value = 1;
  printf("readAcross=%d\n", w.readAcross());
  // ONONE: readAcross=1100

  w.value = 1;
  printf("readParamAcross=%d\n", other.readParamAcross(w));
  // ONONE: readParamAcross=1100

  return 0;
}
