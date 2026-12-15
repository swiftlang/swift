// REQUIRES: OS=windows-msvc

// Both the SDK and Clang define the macros from <float.h>.  Make sure that only
// one definition of each is visible, otherwise Swift sees two declarations.

// RUN: %empty-directory(%t)
// RUN: %{python} %S/Inputs/windows-ucrt-float-macros.py generate %test-resource-dir/clang/include/__float_float.h > %t/macros.h
// RUN: %target-swift-frontend -typecheck -import-objc-header %t/macros.h %s
// RUN: %target-swift-frontend -typecheck -import-objc-header %t/macros.h %s 2> %t/dump.txt
// RUN: %{python} %S/Inputs/windows-ucrt-float-macros.py check %t/dump.txt

// RUN: %target-swift-frontend -typecheck -cxx-interoperability-mode=default -import-objc-header %S/Inputs/windows-ucrt-float-cxx.h %s

_ = DBL_DECIMAL_DIG
_ = FLT_DECIMAL_DIG
_ = LDBL_DECIMAL_DIG
_ = DBL_TRUE_MIN
_ = FLT_HAS_SUBNORM
_ = DBL_MANT_DIG
_ = _DBL_RADIX
