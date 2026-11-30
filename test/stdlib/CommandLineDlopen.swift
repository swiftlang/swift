// RUN: %empty-directory(%t)
// RUN: %target-build-swift -emit-library -parse-as-library %s -o %t/libCommandLineDlopen.so
// RUN: %target-clang %S/Inputs/CommandLineRelocatedEnviron/dlopen_host.c -o %t/dlopen_host -ldl
// RUN: %target-run %t/dlopen_host %t/libCommandLineDlopen.so first "second arg" | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: OS=linux-gnu

// The host program moves environ off the initial stack and then loads the
// Swift runtime with dlopen(), so the runtime cannot find argv by walking the
// initial stack and has to fall back to /proc/self/cmdline.

@_cdecl("printCommandLineArguments")
public func printCommandLineArguments() {
  // CHECK: argc: 4
  print("argc: \(CommandLine.argc)")
  // CHECK-NEXT: arg: {{.*}}dlopen_host
  // CHECK-NEXT: arg: {{.*}}libCommandLineDlopen.so
  // CHECK-NEXT: arg: first
  // CHECK-NEXT: arg: second arg
  for arg in CommandLine.arguments {
    print("arg: \(arg)")
  }
}
