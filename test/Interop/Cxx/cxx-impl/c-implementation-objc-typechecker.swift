// A top-level `@objc @implementation` function follows the rule of `@c`: it
// cannot implement a function with C++ language linkage.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -verify-additional-prefix objc- \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}c-implementation.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: objc_interop
// REQUIRES: swift_feature_CxxImplementation

import CImplementation

// expected-error@+2{{global function 'cxxObjC' must be marked '@cxx' instead of '@objc' to implement C++ function 'cxxObjC'}}{{-1:2-6=cxx}}
@objc @implementation
func cxxObjC(_ x: CInt) -> CInt { x }

@objc @implementation
func cLinkageObjC(_ x: CInt) -> CInt { x }
