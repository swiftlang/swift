// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -cxx-interoperability-mode=default -I %t%{fs-sep}Inputs %t%{fs-sep}test.swift -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}sendable-annotations.h -verify-ignore-unrelated

//--- Inputs/module.modulemap
module SendableAnnotations {
  header "sendable-annotations.h"
  requires cplusplus
}

//--- Inputs/sendable-annotations.h
#include "swift/bridging"

// expected-error@+1 {{multiple SWIFT_UNCHECKED_SENDABLE annotations found on 'MultipleSendableAnnotations'}}
struct SWIFT_UNCHECKED_SENDABLE __attribute__((swift_attr("@Sendable"))) MultipleSendableAnnotations {};
// expected-note@-1 2 {{SWIFT_UNCHECKED_SENDABLE annotation found here}}

// expected-error@+1 {{multiple conflicting annotations found on 'MultipleConflictingAnnotations'}}
struct SWIFT_UNCHECKED_SENDABLE __attribute__((swift_attr("~Sendable"))) MultipleConflictingAnnotations {};
// expected-note@-1 {{SWIFT_UNCHECKED_SENDABLE annotation found here}}
// expected-note@-2 {{'~Sendable' annotation found here}}

//--- test.swift
import SendableAnnotations

_ = MultipleSendableAnnotations()
_ = MultipleConflictingAnnotations()
