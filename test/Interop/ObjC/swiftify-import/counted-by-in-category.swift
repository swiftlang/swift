// REQUIRES: objc_interop

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -I %t \
// RUN:   -strict-memory-safety %t/test.swift -verify -suppress-notes -eager-macro-checking

// Methods declared in a category or class extension are imported into an
// extension that the importer synthesizes for the category and marks @objc.
// The imported methods are ObjC methods, so that is fine for them. A safe
// wrapper is a Swift-only helper, but as a peer macro expansion it would land
// in the same extension, where Swift infers @objc for every member not marked
// @nonobjc. Exposing the wrapper to ObjC is pointless and impossible (its
// parameter types cannot be represented in Objective-C), so it would not
// compile. Such methods do not get safe wrappers yet; methods declared on the
// class itself do.

//--- module.modulemap
module Things {
  header "Things.h"
}

//--- Things.h
#pragma once
#include <ptrcheck.h>

@interface Thing
- (void)direct:(int * __counted_by(n))buf count:(int)n;
@end

@interface Thing (Cat)
- (void)catFill:(int * __counted_by(n))buf count:(int)n;
+ (void)classCatFill:(int * __counted_by(n))buf count:(int)n;
@end

@interface Thing ()
- (void)extFill:(int * __counted_by(n))buf count:(int)n;
@end

//--- test.swift
import Things

func test(t: Thing, b: UnsafeMutableBufferPointer<CInt>) {
  // Declared on the class itself: gets a safe wrapper.
  unsafe t.direct(b)

  // expected-error@+2{{missing argument for parameter 'count' in call}}
  // expected-error@+1{{cannot convert value of type 'UnsafeMutableBufferPointer<CInt>' (aka 'UnsafeMutableBufferPointer<Int32>') to expected argument type 'UnsafeMutablePointer<CInt>' (aka 'UnsafeMutablePointer<Int32>')}}
  unsafe t.catFill(b)
  unsafe t.catFill(b.baseAddress, count: CInt(b.count))

  // expected-error@+2{{missing argument for parameter 'count' in call}}
  // expected-error@+1{{cannot convert value of type 'UnsafeMutableBufferPointer<CInt>' (aka 'UnsafeMutableBufferPointer<Int32>') to expected argument type 'UnsafeMutablePointer<CInt>' (aka 'UnsafeMutablePointer<Int32>')}}
  unsafe Thing.classCatFill(b)
  unsafe Thing.classCatFill(b.baseAddress, count: CInt(b.count))

  // expected-error@+2{{missing argument for parameter 'count' in call}}
  // expected-error@+1{{cannot convert value of type 'UnsafeMutableBufferPointer<CInt>' (aka 'UnsafeMutableBufferPointer<Int32>') to expected argument type 'UnsafeMutablePointer<CInt>' (aka 'UnsafeMutablePointer<Int32>')}}
  unsafe t.extFill(b)
  unsafe t.extFill(b.baseAddress, count: CInt(b.count))
}
