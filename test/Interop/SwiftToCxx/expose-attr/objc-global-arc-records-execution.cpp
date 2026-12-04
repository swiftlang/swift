// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend %S/objc-global-arc-records.swift -module-name Lib -parse-as-library -typecheck -verify -emit-clang-header-path %t/Lib.h -clang-header-expose-decls=has-expose-attr -cxx-interoperability-mode=default -I %S/Inputs -import-objc-header %S/Inputs/arc-records.h
// RUN: %FileCheck %s --check-prefix=HEADER < %t/Lib.h
// RUN: %target-swiftxx-frontend %S/objc-global-arc-records.swift -module-name Lib -parse-as-library -I %S/Inputs -import-objc-header %S/Inputs/arc-records.h -emit-ir -o - | %FileCheck %s --check-prefix=IR
// RUN: %target-interop-build-clangxx -c %s -I %t -I %S/Inputs -o %t/main.o -Wno-return-type-c-linkage
// RUN: %target-interop-build-swift %S/objc-global-arc-records.swift -o %t/main -Xlinker %t/main.o -module-name Lib -parse-as-library -O -I %S/Inputs -import-objc-header %S/Inputs/arc-records.h
// RUN: %target-codesign %t/main
// RUN: %target-run %t/main | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: objc_interop

// C++ calls Swift globals over Clang-imported ARC records, through both
// the @_expose(Cxx) pathway (C++ inline thunks calling the Swift symbols
// directly) and the @objc pathway (C entry points). Exact printed values
// prove the conventions agree on both sides: direct for the loadable
// struct, sret/indirect for the address-only record.
//
// Note the two pathways are checked against different rules. The @objc
// globals lower to plain C symbols: they never go through objc_msgSend,
// never appear in a method table, and need no ObjC type encoding, so
// their signatures are really a C ABI question. The @_expose(Cxx)
// functions are even less constrained: the generated C++ thunks name
// whatever C++ can name, so records that @objc must reject (user-provided
// special members, weak storage, ptrauth) still work through expose.
// This test covers the ARC-only records accepted by both pathways; the
// @objc rejections live in the Sema negative tests.

#include "arc-records.h"
#include "Lib.h"
#include <cstdio>

extern "C" ARCPointInfo objcVend();
extern "C" double objcRead(ARCPointInfo p);
extern "C" PolyARCBox objcVendBox();
extern "C" int objcReadBox(PolyARCBox b);

PolyARCBox makePoly() {
  PolyARCBox b;
  b.object = nullptr;
  b.tag = 7;
  return b;
}

int main() {
  ARCPointInfo pt = Lib::exposedVend();
  std::printf("expose direct: %.0f %.0f %.0f\n", pt.x, pt.y,
              Lib::exposedRead(pt));
  // CHECK: expose direct: 1 2 3

  PolyARCBox b = Lib::exposedVendBox();
  std::printf("expose sret: %d %d\n", b.tag, Lib::exposedReadBox(b));
  // CHECK-NEXT: expose sret: 7 7

  ARCPointInfo q = objcVend();
  std::printf("objc direct: %.0f %.0f %.0f\n", q.x, q.y, objcRead(q));
  // CHECK-NEXT: objc direct: 3 4 34

  PolyARCBox c = objcVendBox();
  std::printf("objc sret: %d %d\n", c.tag, objcReadBox(c));
  // CHECK-NEXT: objc sret: 7 14
  return 0;
}

// The exposed signatures map the conventions across the language boundary:
// direct stubs for the loadable struct, indirect result and opaque
// parameter for the address-only record.
// HEADER-DAG: SWIFT_INLINE_THUNK ARCPointInfo exposedVend()
// HEADER-DAG: swift_interop_passStub_Lib_
// HEADER-DAG: swift_interop_returnStub_Lib_
// HEADER-DAG: SWIFT_INDIRECT_RESULT
// HEADER-DAG: exposedVendBox

// The @objc C entry points use sret for the address-only return and
// direct conventions for the loadable struct.
// IR-DAG: define void @objcVend(ptr noalias sret({{.*}}) captures(none)
// IR-DAG: define void @objcVendBox(ptr noalias sret({{.*}})
// IR-DAG: define i32 @objcReadBox(ptr {{.*}})
