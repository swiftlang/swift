// RUN: %empty-directory(%t)
// RUN: %target-clang -c %S/Inputs/CommandLineRelocatedEnviron/main.c -o %t/main.o
// RUN: %target-build-swift -parse-as-library %import-static-libdispatch -static-stdlib %s %t/main.o -o %t/CommandLineRelocatedEnviron
// RUN: %target-codesign %t/CommandLineRelocatedEnviron
// RUN: %target-run %t/CommandLineRelocatedEnviron first "second arg" | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: static_stdlib
// REQUIRES: OS=linux-gnu

// When the standard library is linked statically, its static constructors are
// ordered together with the program's. The C file in Inputs registers a
// default-priority constructor that calls setenv(), which moves environ off the
// initial stack. CommandLine must still see the arguments that main() received.

@_cdecl("checkCommandLine")
public func checkCommandLine(
  _ argc: CInt,
  _ argv: UnsafeMutableRawPointer
) {
  // CHECK: argc matches: true
  print("argc matches: \(CommandLine.argc == argc)")
  // The runtime should find the same argv array that main() received, rather
  // than a copy reconstructed from /proc/self/cmdline.
  // CHECK-NEXT: argv matches: true
  print("argv matches: \(UnsafeMutableRawPointer(CommandLine.unsafeArgv) == argv)")
  // CHECK-NEXT: arg: first
  // CHECK-NEXT: arg: second arg
  for arg in CommandLine.arguments.dropFirst() {
    print("arg: \(arg)")
  }
}
