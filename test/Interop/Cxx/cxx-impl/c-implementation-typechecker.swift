// `@c` and `@_cdecl` implement functions with C language linkage. A function
// with C++ language linkage is implemented with `@cxx`, whatever its
// signature.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -verify-additional-prefix ordinary- \
// RUN:   -verify-additional-prefix enabled- \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}c-implementation.h \
// RUN:   -I %S%{fs-sep}Inputs

// Without the feature there is no fix-it to `@cxx`.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -verify-additional-prefix ordinary- \
// RUN:   -verify-additional-prefix disabled- \
// RUN:   -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}c-implementation.h \
// RUN:   -I %S%{fs-sep}Inputs

// REQUIRES: swift_feature_CxxImplementation

import CImplementation


// C++ language linkage

// expected-enabled-error@+3{{global function 'cxxLinkage' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxLinkage'}}{{-1:2-3=cxx}}
// expected-disabled-error@+2{{global function 'cxxLinkage' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxLinkage'}}{{none}}
@c @implementation
func cxxLinkage(_ x: CInt) -> CInt { x }

// The fix-it keeps an explicit name.

// expected-enabled-error@+3{{global function 'cxxNamed' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxNamed'}}{{-1:2-3=cxx}}
// expected-disabled-error@+2{{global function 'cxxNamed' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxNamed'}}{{none}}
@c(cxxNamed) @implementation
func cxxNamed(_ x: CInt) -> CInt { x }

// expected-enabled-error@+3{{global function 'cxxAttrOrder' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxAttrOrder'}}{{-1:18-19=cxx}}
// expected-disabled-error@+2{{global function 'cxxAttrOrder' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxAttrOrder'}}{{none}}
@implementation @c
func cxxAttrOrder(_ x: CInt) -> CInt { x }

// Each member of an overload set.

// expected-error@+2{{global function 'cxxOverloaded' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxOverloaded'}}
@c @implementation
func cxxOverloaded(_ x: CInt) -> CInt { x }

// expected-error@+2{{global function 'cxxOverloaded' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxOverloaded'}}
@c @implementation
func cxxOverloaded(_ x: Double) -> CInt { CInt(x) }

// A C++ reference parameter.

// expected-error@+2{{global function 'cxxConstRef' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxConstRef'}}
@c @implementation
func cxxConstRef(_ x: CInt) -> CInt { x }

// expected-error@+2{{global function 'cxxMutableRef' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxMutableRef'}}
@c @implementation
func cxxMutableRef(
  _ x: inout CInt // expected-error{{global function cannot be marked '@c' because inout parameters cannot be represented in C}}
) {}

// The attribute is reported before a signature that does not match.

// expected-error@+2{{global function 'cxxWrongType' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxWrongType'}}
@c @implementation
func cxxWrongType(_ x: Double) -> CInt { CInt(x) }

// Language linkage is not the enclosing block's.

// expected-error@+2{{global function 'cxxInsideExternC' must be marked '@cxx' instead of '@c' to implement C++ function 'cxxInsideExternC'}}
@c @implementation
func cxxInsideExternC(_ x: CInt) -> CInt { x }

// `@_cdecl` names the function with a string literal and gets no fix-it.

// expected-error@+2{{global function 'cxxCDecl' must be marked '@cxx' instead of '@_cdecl' to implement C++ function 'cxxCDecl'}}{{none}}
@_cdecl("cxxCDecl") @implementation
func cxxCDecl(_ x: CInt) -> CInt { x }

// expected-warning@+2{{global function 'cxxEarlyAdopter' must be marked '@cxx' instead of '@_cdecl' to implement C++ function 'cxxEarlyAdopter'; this will become an error after adopting '@implementation'}}
@_objcImplementation @_cdecl("cxxEarlyAdopter")
func cxxEarlyAdopter(_ x: CInt) -> CInt { x }

// In an extension `@c` is rejected as before, and only that is reported.

extension CImplementationNamespace {
  // expected-error@+1{{'@c' can only be applied to global functions}}
  @c @implementation
  static func namespaceMember(_ x: CInt) -> CInt { x }
}

extension CImplementationRecord {
  // expected-error@+1{{'@c' can only be applied to global functions}}
  @c @implementation
  func method(_ x: CInt) -> CInt { x }
}


// C language linkage

@c @implementation
func cLinkage(_ x: CInt) -> CInt { x }

@c(cLinkageInBlock) @implementation
func cLinkageInBlock(_ x: CInt) -> CInt { x }

@_cdecl("cLinkageCDecl") @implementation
func cLinkageCDecl(_ x: CInt) -> CInt { x }

// expected-error@+2{{global function 'cLinkageWrongType' of type '(Double) -> CInt' (aka '(Double) -> Int32') does not match type '(CInt) -> CInt' (aka '(Int32) -> Int32') declared by the header}}
@c @implementation
func cLinkageWrongType(_ x: Double) -> CInt { CInt(x) }
