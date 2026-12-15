// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl

//--- test.swift
@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'cb_opaque_mut' to a C signature}} {{children:
//   expected-note@#cb_opaque_mut{{no safe-interop signature can be derived from the declaration of 'cb_opaque_mut'}}
// }}
public func cb_opaque_mut(_ x: UnsafeRawBufferPointer) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'cb_opaque_mut_compound' to a C signature}} {{children:
//   expected-note@#cb_opaque_mut_compound{{no safe-interop signature can be derived from the declaration of 'cb_opaque_mut_compound'}}
// }}
public func cb_opaque_mut_compound(_ x: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'cbon_opaque_mut' to a C signature}} {{children:
//   expected-note@#cbon_opaque_mut{{no safe-interop signature can be derived from the declaration of 'cbon_opaque_mut'}}
// }}
public func cbon_opaque_mut(_ x: UnsafeRawBufferPointer) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'cbon_opaque_mut_compound' to a C signature}} {{children:
//   expected-note@#cbon_opaque_mut_compound{{no safe-interop signature can be derived from the declaration of 'cbon_opaque_mut_compound'}}
// }}
public func cbon_opaque_mut_compound(_ x: UnsafeRawBufferPointer, _ size: CInt, _ len: CInt) {}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))

// A pointer to an incomplete type is imported as `OpaquePointer`, which has no
// element type, and `__counted_by` counts elements of unknown size. So
// SafeFFCall generates no wrapper, and SafeFFImpl rejects the implementation.
// With a `size * len` count (`_compound`), the count parameters stay in the
// signature, so the C function is found and the error is different. For
// `__sized_by`, which counts bytes, see the `sb_opaque_*` and `sbon_opaque_*`
// cases in sized-by.swift. The implementations here use the read-only raw type
// those cases accept for the same pointer, so treating `__counted_by` like
// `__sized_by` would turn these errors into accepted implementations.
struct fwd_t;

void cb_opaque_mut(struct fwd_t *__counted_by(len) x, int len); // #cb_opaque_mut
void cb_opaque_mut_compound(struct fwd_t *__counted_by(size * len) x, int size, int len); // #cb_opaque_mut_compound
void cbon_opaque_mut(struct fwd_t *__counted_by_or_null(len) x, int len); // #cbon_opaque_mut
void cbon_opaque_mut_compound(struct fwd_t *__counted_by_or_null(size * len) x, int size, int len); // #cbon_opaque_mut_compound
