// REQUIRES: no_asan
// REQUIRES: CODEGENERATOR=AArch64, CODEGENERATOR=ARM, CODEGENERATOR=X86
// REQUIRES: ld.lld
// UNSUPPORTED: OS=windows-msvc

// Static inspection of ELF images whose dynamic relocations are in Android's
// packed format (lld's --pack-dyn-relocs=android), alone and combined with
// RELR. The images are built from -parse-stdlib modules so that the test
// doesn't need an Android SDK. AArch64 images use SHT_ANDROID_RELA. 32-bit ARM
// and i686 images use SHT_ANDROID_REL, which keeps addends in the relocated
// words.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// %{build} builds libCore.so and libUser.so for %{triple} into %{dir}, with
// lld's --pack-dyn-relocs=%{pack}.
// DEFINE: %{triple} =
// DEFINE: %{pack} =
// DEFINE: %{dir} = %t/%{triple}/%{pack}
// DEFINE: %{build} = %empty-directory(%{dir}) \
// DEFINE:   && %clang -target %{triple} -ffreestanding -fPIC -c %t/sections.c -o %{dir}/sections.o \
// DEFINE:   && %swift_frontend_plain -target %{triple} -parse-stdlib -parse-as-library -disable-objc-interop -c %t/Core.swift -module-name Core -emit-module-path %{dir}/Core.swiftmodule -o %{dir}/Core.o \
// DEFINE:   && %swift_frontend_plain -target %{triple} -parse-stdlib -parse-as-library -disable-objc-interop -c %t/User.swift -module-name User -I %{dir} -o %{dir}/User.o \
// DEFINE:   && %clang -target %{triple} -fuse-ld=lld -nostdlib -shared -Wl,--pack-dyn-relocs=%{pack} %{dir}/Core.o %{dir}/sections.o -o %{dir}/libCore.so \
// DEFINE:   && %clang -target %{triple} -fuse-ld=lld -nostdlib -shared -Wl,--pack-dyn-relocs=%{pack} %{dir}/User.o %{dir}/sections.o %{dir}/libCore.so -o %{dir}/libUser.so
// DEFINE: %{readelf} = %llvm-readelf --dynamic-table %{dir}/libCore.so %{dir}/libUser.so
// DEFINE: %{dump} = %target-swift-reflection-dump -no-objc-interop %{dir}/libUser.so %{dir}/libCore.so -dump-type-lowering < %t/types.txt

// REDEFINE: %{triple} = aarch64-unknown-linux-gnu
// REDEFINE: %{pack} = android
// RUN: %{build}
// RUN: %{readelf} | %FileCheck %s --check-prefix=PACKED -DTYPE=ANDROID_RELA
// RUN: %{dump} | %FileCheck %s
// REDEFINE: %{pack} = android+relr
// RUN: %{build}
// RUN: %{readelf} | %FileCheck %s --check-prefixes=PACKED,RELR -DTYPE=ANDROID_RELA
// RUN: %{dump} | %FileCheck %s

// REDEFINE: %{triple} = armv7-unknown-linux-gnueabihf
// REDEFINE: %{pack} = android
// RUN: %{build}
// RUN: %{readelf} | %FileCheck %s --check-prefix=PACKED -DTYPE=ANDROID_REL
// RUN: %{dump} | %FileCheck %s
// REDEFINE: %{pack} = android+relr
// RUN: %{build}
// RUN: %{readelf} | %FileCheck %s --check-prefixes=PACKED,RELR -DTYPE=ANDROID_REL
// RUN: %{dump} | %FileCheck %s

// REDEFINE: %{triple} = i686-unknown-linux-gnu
// REDEFINE: %{pack} = android
// RUN: %{build}
// RUN: %{readelf} | %FileCheck %s --check-prefix=PACKED -DTYPE=ANDROID_REL
// RUN: %{dump} | %FileCheck %s
// REDEFINE: %{pack} = android+relr
// RUN: %{build}
// RUN: %{readelf} | %FileCheck %s --check-prefixes=PACKED,RELR -DTYPE=ANDROID_REL
// RUN: %{dump} | %FileCheck %s

// PACKED:     File: {{.*}}libCore.so
// PACKED-DAG: ([[TYPE]])
// RELR-DAG:   (RELR)
// PACKED:     File: {{.*}}libUser.so
// PACKED-DAG: ([[TYPE]])
// RELR-DAG:   (RELR)

// CHECK:      (struct User.S)
// CHECK-NEXT: (struct size=0 alignment=1 stride=1 num_extra_inhabitants=0 bitwise_takable=1
// CHECK-NEXT:   (field name=x offset=0
// CHECK-NEXT:     (struct size=0 alignment=1 stride=1 num_extra_inhabitants=0 bitwise_takable=1
// CHECK-NEXT:       (field name=a offset=0
// CHECK-NEXT:         (struct size=0 alignment=1 stride=1 num_extra_inhabitants=0 bitwise_takable=1))
// CHECK-NEXT:       (field name=b offset=0
// CHECK-NEXT:         (struct size=0 alignment=1 stride=1 num_extra_inhabitants=0 bitwise_takable=1))))
// CHECK-NEXT:   (field name=y offset=0
// CHECK-NEXT:     (struct size=0 alignment=1 stride=1 num_extra_inhabitants=0 bitwise_takable=1)))

//--- types.txt
4User1SV

//--- Core.swift
public struct Empty {}
public struct Pair {
  var a: Empty
  var b: Empty
}

//--- User.swift
import Core
public struct S {
  var x: Pair
  var y: Empty
}

//--- sections.c
// The reflection section table that swiftrt.o provides. The layout must match
// SwiftReflectionSections in SwiftRT-ELF.cpp.
#define SECTION(name)                                                          \
  __asm__(".pushsection " #name ",\"a\"\n.popsection\n");                      \
  extern const char __start_##name __attribute__((weak, visibility("hidden"))); \
  extern const char __stop_##name __attribute__((weak, visibility("hidden")));
SECTION(swift5_fieldmd)
SECTION(swift5_assocty)
SECTION(swift5_builtin)
SECTION(swift5_capture)
SECTION(swift5_typeref)
SECTION(swift5_reflstr)
SECTION(swift5_protocol_conformances)

#define BOUNDS(name) {&__start_##name, &__stop_##name}
struct Bounds {
  const void *start, *stop;
};
__attribute__((used, visibility("default"))) const struct {
  unsigned long version;
  struct Bounds sections[7];
} __swift5_reflection_sections = {
    1,
    {BOUNDS(swift5_fieldmd), BOUNDS(swift5_assocty), BOUNDS(swift5_builtin),
     BOUNDS(swift5_capture), BOUNDS(swift5_typeref), BOUNDS(swift5_reflstr),
     BOUNDS(swift5_protocol_conformances)}};
