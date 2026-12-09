// REQUIRES: objc_interop

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// The protocol is only forward declared in the module.
// RUN: %target-swift-frontend -typecheck -plugin-path %swift-plugin-dir -I %t/fwd -import-bridging-header %t/fwd/bridging.h \
// RUN:   -strict-memory-safety %t/test.swift -verify -verify-additional-file %t%{fs-sep}fwd%{fs-sep}Coordinators.h \
// RUN:   -suppress-notes -eager-macro-checking

// The protocol header is included by both the bridging header and the module.
// RUN: %target-swift-frontend -typecheck -plugin-path %swift-plugin-dir -I %t/both -import-bridging-header %t/both/bridging.h \
// RUN:   -strict-memory-safety %t/test.swift -verify -suppress-notes -eager-macro-checking

// This is a regression test for `ASSERT(OwningModule || IsInBridgingHeader)` in
// swiftifyImpl. When an ObjC class conforms to a protocol, the importer mirrors
// the protocol's methods onto the class: the mirrored Swift decl's parent is the
// class, but its Clang decl is still the protocol's method. Here the protocol
// has no owning Clang module (it reaches Swift through the bridging header),
// while the class is in a real Clang module, so the two disagreed. Protocol
// requirements, mirrored or not, do not get safe wrappers yet.

//--- fwd/Protocol.h
#pragma once
#include <ptrcheck.h>

@protocol LaunchCoordinating
- (void)waitOnMask:(unsigned long)mask;
- (void)fill:(int * __counted_by(n))buf count:(int)n;
@end

//--- fwd/Coordinators.h
#pragma once
#include <ptrcheck.h>

@protocol LaunchCoordinating;
// expected-warning@+1{{cannot find protocol definition for 'LaunchCoordinating'}}
@interface LaunchCoordinator <LaunchCoordinating>
- (void)direct:(int * __counted_by(n))buf count:(int)n;
@end

//--- fwd/module.modulemap
module Coordinators {
  header "Coordinators.h"
}

//--- fwd/bridging.h
#include <ptrcheck.h>
#include "Protocol.h"
#include "Coordinators.h"

//--- both/Protocol.h
#pragma once
#include <ptrcheck.h>

@protocol LaunchCoordinating
- (void)waitOnMask:(unsigned long)mask;
- (void)fill:(int * __counted_by(n))buf count:(int)n;
@end

//--- both/Coordinators.h
#pragma once
#include <ptrcheck.h>
#include "Protocol.h"

@interface LaunchCoordinator <LaunchCoordinating>
- (void)direct:(int * __counted_by(n))buf count:(int)n;
@end

//--- both/module.modulemap
module Coordinators {
  header "Coordinators.h"
}

//--- both/bridging.h
#include <ptrcheck.h>
#include "Protocol.h"
#include "Coordinators.h"

//--- test.swift
import Coordinators

func test(c: LaunchCoordinator, b: UnsafeMutableBufferPointer<CInt>) {
  // Member lookup on the class mirrors the protocol's members onto it.
  c.wait(onMask: 1)

  // Declared on the class itself: gets a safe wrapper.
  unsafe c.direct(b)

  // Mirrored protocol requirement: no safe wrapper.
  // expected-error@+2{{missing argument for parameter 'count' in call}}
  // expected-error@+1{{cannot convert value of type 'UnsafeMutableBufferPointer<CInt>' (aka 'UnsafeMutableBufferPointer<Int32>') to expected argument type 'UnsafeMutablePointer<CInt>' (aka 'UnsafeMutablePointer<Int32>')}}
  unsafe c.fill(b)
  unsafe c.fill(b.baseAddress, count: CInt(b.count))
}
