// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend %s -module-name Functions -language-mode 4 -clang-header-expose-decls=all-public -typecheck -verify -emit-clang-header-path %t/header.h
// RUN: %FileCheck %s --check-prefix=EMPTY < %t/header.h

// RUN: %check-interop-cxx-header-in-clang(%t/header.h)

// An empty associated value list is still accepted in Swift 4 mode. The case
// has no payload to project.
public enum enumEmptyAssociatedValueList {
    case A() // expected-warning {{enum element with associated values must have at least one associated value}}
    // expected-note@-1 {{did you mean to remove the empty associated value list?}}
    // expected-note@-2 {{did you mean to explicitly add a 'Void' associated value?}}
    case B
}

// EMPTY: class SWIFT_SYMBOL("{{.*}}") enumEmptyAssociatedValueList final {
// EMPTY: SWIFT_INLINE_THUNK bool isA() const;
// EMPTY-NOT: getA()
// EMPTY: SWIFT_INLINE_THUNK bool isB() const;
