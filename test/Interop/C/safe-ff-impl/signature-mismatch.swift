// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// The expected notes point at the C declarations, so test.h is verified too,
// including the expansions of the SafeFFCall overloads of the C functions.
// RUN: %target-verify-safe-ff-impl %t/test.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

// Checks the errors for `@c @implementation` functions with safe parameter
// types whose signature doesn't match the one SafeFFImpl expects for the C
// function they implement.
//
// Each test function is named after its C declaration, followed by the
// mistake its Swift implementation makes:
//
//   <attribute>_<pointee>_<mut|const>[_ne][_restrict][_<nullability>]
//       [_<count>][_two]_impl_<mistake>
//
// All parts except `two` and `impl_<mistake>` describe the first pointer
// parameter, `p` or `a`.
//
// - <attribute>: `cb` for `__counted_by`, `cbon` for `__counted_by_or_null`
//   or `sb` for `__sized_by`.
// - <pointee>: `int`, `void`, `byte` (`unsigned char`) or `opaque`
//   (`struct fwd_t`, an incomplete type).
// - `mut` or `const`: the pointee is mutable or `const`.
// - `ne`: the parameter is `__noescape`. An `sb` one is also `restrict`,
//   without which it has no safe signature.
// - `restrict`: the parameter is `restrict`, so its span has no cells.
// - <nullability>: `nonnull` for `_Nonnull` or `nullable` for `_Nullable`.
//   Omitted if the nullability is unspecified.
// - <count>: `compound` for `size * len`, where `int size, int len` follow
//   `p`. Omitted for a plain count, `int n`, which follows `p`.
// - `two`: the parameters are `a`, then `const int * __counted_by(m) b`, then
//   `int n, int m`. `n` bounds `a`.
// - `impl_<mistake>`: what the Swift implementation gets wrong:
//   - its parameter type, named after the wrong type, including `inout` if
//     it has one (e.g. `impl_span`, `impl_inout_mutable_span`,
//     `impl_span_of_cells`);
//   - `impl_element_int`: cells of `Int` instead of `CInt`;
//   - `impl_inout`, `impl_consuming`: only its parameter's ownership;
//   - `impl_optional`, `impl_non_optional`: only whether its parameter type
//     is Optional;
//   - `impl_wrong_label`: a label, `x`, on a parameter that has none;
//   - `impl_dropped_counts`: it drops counts that must be kept;
//   - `impl_swapped`: its parameters are swapped;
//   - `impl_early_adopter`: it's spelled `@_objcImplementation`, and takes a
//     buffer pointer instead of a span. It should be an error, not a warning;
//     once that spelling is rejected for SafeFFImpl (#95735), this case can
//     go.
//
// The test functions whose C function has no bounds annotations are named
// after their C declaration instead.

//--- test.swift
@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_mut_impl_unsafe_buffer_pointer' parameter 1 has type 'UnsafeBufferPointer<CInt>' (aka 'UnsafeBufferPointer<Int32>'), but the matching C declaration requires 'UnsafeMutableBufferPointer<CInt>' (aka 'UnsafeMutableBufferPointer<Int32>')}} {{children:
//   expected-note@#cb_int_mut_impl_unsafe_buffer_pointer{{'cb_int_mut_impl_unsafe_buffer_pointer' can be implemented in Swift as '@c @implementation func cb_int_mut_impl_unsafe_buffer_pointer(_ p: UnsafeMutableBufferPointer<CInt>)'}}
// }}
public func cb_int_mut_impl_unsafe_buffer_pointer(_ p: UnsafeBufferPointer<CInt>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_mut_ne_impl_span' parameter 1 has type 'Span<CInt>' (aka 'Span<Int32>'), but the matching C declaration requires 'Span<MutableCell<CInt>>' (aka 'Span<MutableCell<Int32>>')}} {{children:
//   expected-note@#cb_int_mut_ne_impl_span{{'cb_int_mut_ne_impl_span' can be implemented in Swift as '@c @implementation func cb_int_mut_ne_impl_span(_ p: Span<MutableCell<CInt>>)'}}
// }}
public func cb_int_mut_ne_impl_span(_ p: Span<CInt>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_mut_ne_impl_consuming' parameter 1 is declared 'consuming', but the matching C declaration requires 'default'}} {{children:
//   expected-note@#cb_int_mut_ne_impl_consuming{{'cb_int_mut_ne_impl_consuming' can be implemented in Swift as '@c @implementation func cb_int_mut_ne_impl_consuming(_ p: Span<MutableCell<CInt>>)'}}
// }}
public func cb_int_mut_ne_impl_consuming(_ p: consuming Span<MutableCell<CInt>>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_impl_unsafe_buffer_pointer' parameter 1 has type 'UnsafeBufferPointer<CInt>' (aka 'UnsafeBufferPointer<Int32>'), but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cb_int_const_ne_impl_unsafe_buffer_pointer{{'cb_int_const_ne_impl_unsafe_buffer_pointer' can be implemented in Swift as '@c @implementation func cb_int_const_ne_impl_unsafe_buffer_pointer(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_impl_unsafe_buffer_pointer(_ p: UnsafeBufferPointer<CInt>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_impl_inout_mutable_span' parameter 1 has type 'MutableSpan<CInt>' (aka 'MutableSpan<Int32>'), but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cb_int_const_ne_impl_inout_mutable_span{{'cb_int_const_ne_impl_inout_mutable_span' can be implemented in Swift as '@c @implementation func cb_int_const_ne_impl_inout_mutable_span(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_impl_inout_mutable_span(_ p: inout MutableSpan<CInt>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_impl_inout' parameter 1 is declared 'inout', but the matching C declaration requires 'default'}} {{children:
//   expected-note@#cb_int_const_ne_impl_inout{{'cb_int_const_ne_impl_inout' can be implemented in Swift as '@c @implementation func cb_int_const_ne_impl_inout(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_impl_inout(_ p: inout Span<Cell<CInt>>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_impl_element_int' parameter 1 has type 'Span<Cell<Int>>', but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cb_int_const_ne_impl_element_int{{'cb_int_const_ne_impl_element_int' can be implemented in Swift as '@c @implementation func cb_int_const_ne_impl_element_int(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_impl_element_int(_ p: Span<Cell<Int>>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_impl_raw_span' parameter 1 has type 'RawSpan', but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cb_int_const_ne_impl_raw_span{{'cb_int_const_ne_impl_raw_span' can be implemented in Swift as '@c @implementation func cb_int_const_ne_impl_raw_span(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_impl_raw_span(_ p: RawSpan) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_impl_span' parameter 1 has type 'Span<CInt>' (aka 'Span<Int32>'), but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cb_int_const_ne_impl_span{{'cb_int_const_ne_impl_span' can be implemented in Swift as '@c @implementation func cb_int_const_ne_impl_span(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_impl_span(_ p: Span<CInt>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_restrict_impl_span_of_cells' parameter 1 has type 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>'), but the matching C declaration requires 'Span<CInt>' (aka 'Span<Int32>')}} {{children:
//   expected-note@#cb_int_const_ne_restrict_impl_span_of_cells{{'cb_int_const_ne_restrict_impl_span_of_cells' can be implemented in Swift as '@c @implementation func cb_int_const_ne_restrict_impl_span_of_cells(_ p: Span<CInt>)'}}
// }}
public func cb_int_const_ne_restrict_impl_span_of_cells(_ p: Span<Cell<CInt>>) {}

@c @implementation
// expected-error@-1{{could not find imported function 'cb_int_const_ne_impl_wrong_label' matching global function 'cb_int_const_ne_impl_wrong_label(x:)'; make sure you import the module or header that declares it}}
public func cb_int_const_ne_impl_wrong_label(x p: Span<Cell<CInt>>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_impl_optional' parameter 1 has type 'Span<Cell<CInt>>?' (aka 'Optional<Span<Cell<Int32>>>'), but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cb_int_const_ne_impl_optional{{'cb_int_const_ne_impl_optional' can be implemented in Swift as '@c @implementation func cb_int_const_ne_impl_optional(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_impl_optional(_ p: Span<Cell<CInt>>?) {}

@c @implementation
// expected-error@+6{{'@implementation' global function 'cb_int_const_ne_two_impl_swapped' parameter 1 has type 'UnsafeBufferPointer<CInt>' (aka 'UnsafeBufferPointer<Int32>'), but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cb_int_const_ne_two_impl_swapped{{'cb_int_const_ne_two_impl_swapped' can be implemented in Swift as '@c @implementation func cb_int_const_ne_two_impl_swapped(_ a: Span<Cell<CInt>>, _ b: UnsafeBufferPointer<CInt>)'}}
// }}
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_two_impl_swapped' parameter 2 has type 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>'), but the matching C declaration requires 'UnsafeBufferPointer<CInt>' (aka 'UnsafeBufferPointer<Int32>')}} {{children:
//   expected-note@#cb_int_const_ne_two_impl_swapped{{'cb_int_const_ne_two_impl_swapped' can be implemented in Swift as '@c @implementation func cb_int_const_ne_two_impl_swapped(_ a: Span<Cell<CInt>>, _ b: UnsafeBufferPointer<CInt>)'}}
// }}
public func cb_int_const_ne_two_impl_swapped(_ b: UnsafeBufferPointer<CInt>, _ a: Span<Cell<CInt>>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_nonnull_impl_optional' parameter 1 has type 'Span<Cell<CInt>>?' (aka 'Optional<Span<Cell<Int32>>>'), but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cb_int_const_ne_nonnull_impl_optional{{'cb_int_const_ne_nonnull_impl_optional' can be implemented in Swift as '@c @implementation func cb_int_const_ne_nonnull_impl_optional(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_nonnull_impl_optional(_ p: Span<Cell<CInt>>?) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_nullable_impl_optional' parameter 1 has type 'Span<Cell<CInt>>?' (aka 'Optional<Span<Cell<Int32>>>'), but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cb_int_const_ne_nullable_impl_optional{{'cb_int_const_ne_nullable_impl_optional' can be implemented in Swift as '@c @implementation func cb_int_const_ne_nullable_impl_optional(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_nullable_impl_optional(_ p: Span<Cell<CInt>>?) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cbon_int_mut_ne_nullable_impl_non_optional' parameter 1 has type 'Span<MutableCell<CInt>>' (aka 'Span<MutableCell<Int32>>'), but the matching C declaration requires 'Span<MutableCell<CInt>>?' (aka 'Optional<Span<MutableCell<Int32>>>')}} {{children:
//   expected-note@#cbon_int_mut_ne_nullable_impl_non_optional{{'cbon_int_mut_ne_nullable_impl_non_optional' can be implemented in Swift as '@c @implementation func cbon_int_mut_ne_nullable_impl_non_optional(_ p: Span<MutableCell<CInt>>?)'}}
// }}
public func cbon_int_mut_ne_nullable_impl_non_optional(_ p: Span<MutableCell<CInt>>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cbon_int_const_impl_optional' parameter 1 has type 'UnsafeBufferPointer<CInt>?' (aka 'Optional<UnsafeBufferPointer<Int32>>'), but the matching C declaration requires 'UnsafeBufferPointer<CInt>' (aka 'UnsafeBufferPointer<Int32>')}} {{children:
//   expected-note@#cbon_int_const_impl_optional{{'cbon_int_const_impl_optional' can be implemented in Swift as '@c @implementation func cbon_int_const_impl_optional(_ p: UnsafeBufferPointer<CInt>)'}}
// }}
public func cbon_int_const_impl_optional(_ p: UnsafeBufferPointer<CInt>?) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cbon_int_const_ne_nonnull_impl_optional' parameter 1 has type 'Span<Cell<CInt>>?' (aka 'Optional<Span<Cell<Int32>>>'), but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cbon_int_const_ne_nonnull_impl_optional{{'cbon_int_const_ne_nonnull_impl_optional' can be implemented in Swift as '@c @implementation func cbon_int_const_ne_nonnull_impl_optional(_ p: Span<Cell<CInt>>)'}}
// }}
public func cbon_int_const_ne_nonnull_impl_optional(_ p: Span<Cell<CInt>>?) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'cbon_int_const_ne_nullable_impl_non_optional' parameter 1 has type 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>'), but the matching C declaration requires 'Span<Cell<CInt>>?' (aka 'Optional<Span<Cell<Int32>>>')}} {{children:
//   expected-note@#cbon_int_const_ne_nullable_impl_non_optional{{'cbon_int_const_ne_nullable_impl_non_optional' can be implemented in Swift as '@c @implementation func cbon_int_const_ne_nullable_impl_non_optional(_ p: Span<Cell<CInt>>?)'}}
// }}
public func cbon_int_const_ne_nullable_impl_non_optional(_ p: Span<Cell<CInt>>) {}

@c @implementation
// expected-error@-1{{could not find imported function 'sb_void_mut_compound_impl_dropped_counts' matching global function 'sb_void_mut_compound_impl_dropped_counts'; make sure you import the module or header that declares it}}
public func sb_void_mut_compound_impl_dropped_counts(_ p: UnsafeMutableRawBufferPointer) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'sb_byte_const_ne_impl_span' parameter 1 has type 'Span<CUnsignedChar>' (aka 'Span<UInt8>'), but the matching C declaration requires 'RawSpan'}} {{children:
//   expected-note@#sb_byte_const_ne_impl_span{{'sb_byte_const_ne_impl_span' can be implemented in Swift as '@c @implementation func sb_byte_const_ne_impl_span(_ p: RawSpan)'}}
// }}
public func sb_byte_const_ne_impl_span(_ p: Span<CUnsignedChar>) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'sb_opaque_mut_impl_unsafe_mutable_raw_buffer_pointer' parameter 1 has type 'UnsafeMutableRawBufferPointer', but the matching C declaration requires 'UnsafeRawBufferPointer'}} {{children:
//   expected-note@#sb_opaque_mut_impl_unsafe_mutable_raw_buffer_pointer{{'sb_opaque_mut_impl_unsafe_mutable_raw_buffer_pointer' can be implemented in Swift as '@c @implementation func sb_opaque_mut_impl_unsafe_mutable_raw_buffer_pointer(_ p: UnsafeRawBufferPointer)'}}
// }}
public func sb_opaque_mut_impl_unsafe_mutable_raw_buffer_pointer(_ p: UnsafeMutableRawBufferPointer) {}

@c @implementation
// expected-error@+3{{'@implementation' global function 'sb_opaque_mut_ne_impl_inout_mutable_raw_span' parameter 1 has type 'MutableRawSpan', but the matching C declaration requires 'RawSpan'}} {{children:
//   expected-note@#sb_opaque_mut_ne_impl_inout_mutable_raw_span{{'sb_opaque_mut_ne_impl_inout_mutable_raw_span' can be implemented in Swift as '@c @implementation func sb_opaque_mut_ne_impl_inout_mutable_raw_span(_ p: RawSpan)'}}
// }}
public func sb_opaque_mut_ne_impl_inout_mutable_raw_span(_ p: inout MutableRawSpan) {}

@c @_objcImplementation
// expected-error@+3{{'@implementation' global function 'cb_int_const_ne_impl_early_adopter' parameter 1 has type 'UnsafeBufferPointer<CInt>' (aka 'UnsafeBufferPointer<Int32>'), but the matching C declaration requires 'Span<Cell<CInt>>' (aka 'Span<Cell<Int32>>')}} {{children:
//   expected-note@#cb_int_const_ne_impl_early_adopter{{'cb_int_const_ne_impl_early_adopter' can be implemented in Swift as '@c @implementation func cb_int_const_ne_impl_early_adopter(_ p: Span<Cell<CInt>>)'}}
// }}
public func cb_int_const_ne_impl_early_adopter(_ p: UnsafeBufferPointer<CInt>) {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'unannotated_int_const' to a C signature}} {{children:
//   expected-note@#unannotated_int_const{{no safe-interop signature can be derived from the declaration of 'unannotated_int_const'}}
// }}
public func unannotated_int_const(_ p: UnsafeBufferPointer<CInt>) {}

// The selector error is #95187.
@c @implementation
// expected-error@+3{{global function cannot be marked '@c' because its result type cannot be represented in C}}
// expected-note@+2{{Swift structs cannot be represented in C}}
// expected-error@+1{{selector 'unannotated_int_const_impl_safe_result::' for global function 'unannotated_int_const_impl_safe_result' not found in header; did you mean 'unannotated_int_const_impl_safe_result'?}}
public func unannotated_int_const_impl_safe_result(_ p: UnsafePointer<CInt>!, _ n: CInt) -> UnsafeBufferPointer<CInt> {}

@c @implementation
// expected-error@-1{{cannot lower safe-interop '@implementation' of global function 'unannotated_int_const_ne' to a C signature}} {{children:
//   expected-note@#unannotated_int_const_ne{{no safe-interop signature can be derived from the declaration of 'unannotated_int_const_ne'}}
// }}
public func unannotated_int_const_ne(_ p: Span<Cell<CInt>>, _ n: CInt) {}

//--- test.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
// expected-note@+1{{expanded from macro '__counted_by_or_null'}}
#define __counted_by_or_null(x) __attribute__((__counted_by_or_null__(x)))
#define __sized_by(x) __attribute__((__sized_by__(x)))
#define __noescape __attribute__((noescape))
struct fwd_t;

void cb_int_mut_impl_unsafe_buffer_pointer(int * __counted_by(n) p, int n); // #cb_int_mut_impl_unsafe_buffer_pointer
// expected-expansion@-1:74{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cb_int_mut_impl_unsafe_buffer_pointer(_ p: UnsafeMutableBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cb_int_mut_impl_unsafe_buffer_pointer(p.baseAddress, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void cb_int_mut_ne_impl_span(int * __counted_by(n) __noescape p, int n); // #cb_int_mut_ne_impl_span
// expected-expansion@-1:71{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func cb_int_mut_ne_impl_span(_ p: inout MutableSpan<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_mut_ne_impl_span(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_mut_ne_impl_consuming(int * __counted_by(n) __noescape p, int n); // #cb_int_mut_ne_impl_consuming
// expected-expansion@-1:76{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func cb_int_mut_ne_impl_consuming(_ p: inout MutableSpan<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_mut_ne_impl_consuming(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_impl_unsafe_buffer_pointer(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_impl_unsafe_buffer_pointer
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_impl_unsafe_buffer_pointer(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_impl_unsafe_buffer_pointer(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_impl_inout_mutable_span(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_impl_inout_mutable_span
// expected-expansion@-1:93{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_impl_inout_mutable_span(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_impl_inout_mutable_span(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_impl_inout(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_impl_inout
// expected-expansion@-1:80{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_impl_inout(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_impl_inout(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_impl_element_int(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_impl_element_int
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_impl_element_int(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_impl_element_int(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_impl_raw_span(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_impl_raw_span
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_impl_raw_span(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_impl_raw_span(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_impl_span(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_impl_span
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_impl_span(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_impl_span(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_restrict_impl_span_of_cells(const int *__restrict__ __counted_by(n) __noescape p, int n); // #cb_int_const_ne_restrict_impl_span_of_cells
// expected-expansion@-1:109{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_restrict_impl_span_of_cells(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_restrict_impl_span_of_cells(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_impl_wrong_label(const int * __counted_by(n) __noescape p, int n);
// expected-expansion@-1:86{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_impl_wrong_label(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_impl_wrong_label(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_impl_optional(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_impl_optional
// expected-expansion@-1:83{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_impl_optional(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_impl_optional(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_two_impl_swapped(const int * __counted_by(n) __noescape a, const int * __counted_by(m) b, int n, int m); // #cb_int_const_ne_two_impl_swapped
// expected-expansion@-1:124{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_two_impl_swapped(_ a: Span<CInt>, _ b: UnsafeBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: a.count)!|}}
//   expected-remark@4{{macro content: |    let m = CInt(exactly: b.count)!|}}
//   expected-remark@5{{macro content: |    let _aPtr = a.withUnsafeBufferPointer {|}}
//   expected-remark@6{{macro content: |        unsafe $0|}}
//   expected-remark@7{{macro content: |    }|}}
//   expected-remark@8{{macro content: |    defer {|}}
//   expected-remark@9{{macro content: |        _fixLifetime(a)|}}
//   expected-remark@10{{macro content: |    }|}}
//   expected-remark@11{{macro content: |    return unsafe cb_int_const_ne_two_impl_swapped(_aPtr.baseAddress, b.baseAddress, n, m)|}}
//   expected-remark@12{{macro content: |}|}}
// }}

void cb_int_const_ne_nonnull_impl_optional(const int * _Nonnull __counted_by(n) __noescape p, int n); // #cb_int_const_ne_nonnull_impl_optional
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nonnull_impl_optional(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_nonnull_impl_optional(_pPtr.baseAddress!, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_nullable_impl_optional(const int * _Nullable __counted_by(n) __noescape p, int n); // #cb_int_const_ne_nullable_impl_optional
// expected-expansion@-1:102{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_nullable_impl_optional(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_nullable_impl_optional(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cbon_int_mut_ne_nullable_impl_non_optional(int * _Nullable __counted_by_or_null(n) __noescape p, int n); // #cbon_int_mut_ne_nullable_impl_non_optional
// expected-expansion@-1:108{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_lifetime(p: copy p) @_disfavoredOverload public func cbon_int_mut_ne_nullable_impl_non_optional(_ p: inout MutableSpan<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p?.withUnsafeMutableBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_int_mut_ne_nullable_impl_non_optional(_pPtr?.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cbon_int_const_impl_optional(const int * __counted_by_or_null(n) p, int n); // #cbon_int_const_impl_optional
// expected-expansion@-1:79{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func cbon_int_const_impl_optional(_ p: UnsafeBufferPointer<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe cbon_int_const_impl_optional(p.baseAddress, n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

// expected-warning@+1{{combining '__counted_by_or_null' and '_Nonnull'; did you mean '__counted_by' instead?}}
void cbon_int_const_ne_nonnull_impl_optional(const int * _Nonnull __counted_by_or_null(n) __noescape p, int n); // #cbon_int_const_ne_nonnull_impl_optional
// expected-expansion@-1:110{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_nonnull_impl_optional(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_int_const_ne_nonnull_impl_optional(_pPtr.baseAddress!, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cbon_int_const_ne_nullable_impl_non_optional(const int * _Nullable __counted_by_or_null(n) __noescape p, int n); // #cbon_int_const_ne_nullable_impl_non_optional
// expected-expansion@-1:116{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cbon_int_const_ne_nullable_impl_non_optional(_ p: Span<CInt>?) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p?.count ?? 0)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p?.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cbon_int_const_ne_nullable_impl_non_optional(_pPtr?.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_void_mut_compound_impl_dropped_counts(void * __sized_by(size * len) p, int size, int len);
// expected-expansion@-1:97{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_void_mut_compound_impl_dropped_counts(_ p: UnsafeMutableRawBufferPointer, _ size: CInt, _ len: CInt) {|}}
//   expected-remark@3{{macro content: |    if p.count != (size * len) {|}}
//   expected-remark@4{{macro content: |      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@5{{macro content: |        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {|}}
//   expected-remark@6{{macro content: |          fatalError("bounds check failure in \\(function): expected \\(expected) but got \\(actual)")|}}
//   expected-remark@7{{macro content: |        }|}}
//   expected-remark@8{{macro content: |        _fail("sb_void_mut_compound_impl_dropped_counts", expected, actual)|}}
//   expected-remark@9{{macro content: |      }|}}
//   expected-remark@10{{macro content: |      _boundsCheckFailure((size * len), p.count)|}}
//   expected-remark@11{{macro content: |    }|}}
//   expected-remark@12{{macro content: |    return unsafe sb_void_mut_compound_impl_dropped_counts(p.baseAddress, size, len)|}}
//   expected-remark@13{{macro content: |}|}}
// }}

void sb_byte_const_ne_impl_span(const unsigned char *__restrict__ __sized_by(n) __noescape p, int n); // #sb_byte_const_ne_impl_span
// expected-expansion@-1:100{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_byte_const_ne_impl_span(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_byte_const_ne_impl_span(_pPtr.baseAddress?.assumingMemoryBound(to: CUnsignedChar.self), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void sb_opaque_mut_impl_unsafe_mutable_raw_buffer_pointer(struct fwd_t * __sized_by(n) p, int n); // #sb_opaque_mut_impl_unsafe_mutable_raw_buffer_pointer
// expected-expansion@-1:96{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload public func sb_opaque_mut_impl_unsafe_mutable_raw_buffer_pointer(_ p: UnsafeRawBufferPointer) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    return unsafe sb_opaque_mut_impl_unsafe_mutable_raw_buffer_pointer(OpaquePointer(p.baseAddress), n)|}}
//   expected-remark@5{{macro content: |}|}}
// }}

void sb_opaque_mut_ne_impl_inout_mutable_raw_span(struct fwd_t *__restrict__ __sized_by(n) __noescape p, int n); // #sb_opaque_mut_ne_impl_inout_mutable_raw_span
// expected-expansion@-1:111{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func sb_opaque_mut_ne_impl_inout_mutable_raw_span(_ p: RawSpan) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.byteCount)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBytes {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe sb_opaque_mut_ne_impl_inout_mutable_raw_span(OpaquePointer(_pPtr.baseAddress), n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void cb_int_const_ne_impl_early_adopter(const int * __counted_by(n) __noescape p, int n); // #cb_int_const_ne_impl_early_adopter
// expected-expansion@-1:88{{
//   expected-remark@1{{macro content: |/// This is an auto-generated wrapper for safer interop|}}
//   expected-remark@2{{macro content: |@_alwaysEmitIntoClient @inline(always) @available(visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload public func cb_int_const_ne_impl_early_adopter(_ p: Span<CInt>) {|}}
//   expected-remark@3{{macro content: |    let n = CInt(exactly: p.count)!|}}
//   expected-remark@4{{macro content: |    let _pPtr = p.withUnsafeBufferPointer {|}}
//   expected-remark@5{{macro content: |        unsafe $0|}}
//   expected-remark@6{{macro content: |    }|}}
//   expected-remark@7{{macro content: |    defer {|}}
//   expected-remark@8{{macro content: |        _fixLifetime(p)|}}
//   expected-remark@9{{macro content: |    }|}}
//   expected-remark@10{{macro content: |    return unsafe cb_int_const_ne_impl_early_adopter(_pPtr.baseAddress, n)|}}
//   expected-remark@11{{macro content: |}|}}
// }}

void unannotated_int_const(const int *p, int n); // #unannotated_int_const

const int *unannotated_int_const_impl_safe_result(const int *p, int n);

void unannotated_int_const_ne(const int * __noescape p, int n); // #unannotated_int_const_ne
