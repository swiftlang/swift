// RUN: %empty-directory(%t/noskip)
// RUN: %empty-directory(%t/skip)
// RUN: %target-swift-frontend -emit-module %s -module-name LT -o %t/noskip/LT.swiftmodule
// RUN: %target-swift-frontend -emit-module %s -module-name LT -experimental-skip-non-inlinable-function-bodies-without-types -o %t/skip/LT.swiftmodule
// RUN: sed -ne '/\/\/ *DEMANGLE-DECL: /s/\/\/ *DEMANGLE-DECL: *//p' < %s > %t/input
// RUN: %lldb-moduleimport-test %t/noskip/LT.swiftmodule -decl-from-mangled=%t/input | %FileCheck %s
// RUN: %lldb-moduleimport-test %t/skip/LT.swiftmodule -decl-from-mangled=%t/input | %FileCheck %s

// Make sure local types in default arguments are serialized even if the
// function body is skipped.

func noTypesInBody(_ x: Int = { struct InDefaultArg { var v = 1 }; return InDefaultArg().v }()) -> Int {
  x
}

func typesInBody() {
  struct InBody {}
  _ = InBody()
}

// DEMANGLE-DECL: $s2LT11typesInBodyyyF0cD0L_V
// CHECK: LT.(file).typesInBody().InBody

// DEMANGLE-DECL: $s2LT13noTypesInBodyyS2iFfA_SiycfU_0D10DefaultArgL_V
// CHECK: LT.(file).noTypesInBody(_:).default argument initializer.serialized abstract closure.InDefaultArg
