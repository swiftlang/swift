// This test runs another test, custom-destructors-non-virtual.swift, with
// WIN_TRIVIAL defined, which makes some of its classes small enough and
// trivially copyable, so the MSVC ABI passes them in registers.

// RUN: %empty-directory(%t)
// RUN: %target-build-swift %S/custom-destructors-non-virtual.swift -I %S/Inputs -o %t/exe -Xfrontend -enable-experimental-cxx-interop -Xcc -DWIN_TRIVIAL
// RUN: %target-codesign %t/exe
// RUN: %target-run %t/exe
// RUN: %target-build-swift %S/custom-destructors-non-virtual.swift -I %S/Inputs -o %t/exe-opt -Xfrontend -enable-experimental-cxx-interop -Xcc -DWIN_TRIVIAL -O
// RUN: %target-codesign %t/exe-opt
// RUN: %target-run %t/exe-opt

// REQUIRES: executable_test
// REQUIRES: OS=windows-msvc
