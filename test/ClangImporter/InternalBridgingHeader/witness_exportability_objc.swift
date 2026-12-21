/// Check witnesses that come from the internal bridging header.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t --leading-lines

// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -typecheck \
// RUN:   %t/main.swift -internal-import-bridging-header %t/bridging-header.h \
// RUN:   -enable-library-evolution -swift-version 6 \
// RUN:   -verify -verify-ignore-unrelated -verify-ignore-unknown

// REQUIRES: objc_interop

//--- bridging-header.h
#import <Foundation.h>

@interface NSObject (BridgingHeaderExtras)
- (void)bridgingHeaderMethod;
@end

//--- main.swift
public import Foundation

public protocol P {
  func bridgingHeaderMethod() // expected-note {{requirement 'bridgingHeaderMethod()' declared here}}
}

extension NSObject: P {} // expected-warning {{cannot use instance method 'bridgingHeaderMethod()' to satisfy a requirement of protocol 'P' in a public or '@usableFromInline' conformance; it was imported via the internal bridging header; this will be an error in a future Swift language mode}}
