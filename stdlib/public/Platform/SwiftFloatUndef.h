//===--- SwiftFloatUndef.h ------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_FLOAT_UNDEF_H
#define SWIFT_FLOAT_UNDEF_H

// Macros that both the SDK's <float.h> and Clang's <float.h> define.  Clang's
// definitions are the ones that clients should see.  The test in
// test/ClangImporter/windows-ucrt-float-macros.swift checks this list.
//
// This only makes sense if Clang's <float.h> is going to redefine the macros.
// If the Clang builtin headers aren't available (for instance because the
// resource directory doesn't contain them), the SDK's definitions are the only
// ones there are, so leave them alone.

#if __has_include(<__float_float.h>)

#undef DBL_DECIMAL_DIG
#undef DBL_DIG
#undef DBL_EPSILON
#undef DBL_HAS_SUBNORM
#undef DBL_MANT_DIG
#undef DBL_MAX
#undef DBL_MAX_10_EXP
#undef DBL_MAX_EXP
#undef DBL_MIN
#undef DBL_MIN_10_EXP
#undef DBL_MIN_EXP
#undef DBL_TRUE_MIN
#undef DECIMAL_DIG
#undef FLT_DECIMAL_DIG
#undef FLT_DIG
#undef FLT_EPSILON
#undef FLT_EVAL_METHOD
#undef FLT_HAS_SUBNORM
#undef FLT_MANT_DIG
#undef FLT_MAX
#undef FLT_MAX_10_EXP
#undef FLT_MAX_EXP
#undef FLT_MIN
#undef FLT_MIN_10_EXP
#undef FLT_MIN_EXP
#undef FLT_RADIX
#undef FLT_ROUNDS
#undef FLT_TRUE_MIN
#undef LDBL_DIG
#undef LDBL_EPSILON
#undef LDBL_HAS_SUBNORM
#undef LDBL_MANT_DIG
#undef LDBL_MAX
#undef LDBL_MAX_10_EXP
#undef LDBL_MAX_EXP
#undef LDBL_MIN
#undef LDBL_MIN_10_EXP
#undef LDBL_MIN_EXP
#undef LDBL_TRUE_MIN

#endif // __has_include(<__float_float.h>)

#endif
