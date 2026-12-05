// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -I %t%{fs-sep}Inputs -Xcc -fblocks %t%{fs-sep}test.swift \
// RUN:   -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}blocks.h

// REQUIRES: objc_interop

// A block parameter annotated with SWIFT_NOESCAPE is imported as a
// non-escaping closure, like one annotated with __attribute__((noescape)).

//--- Inputs/module.modulemap
module Blocks {
  header "blocks.h"
}

//--- Inputs/blocks.h
#include <swift/bridging.h>

void takesBlock(void (^b)(void));
void takesClangNoEscapeBlock(__attribute__((noescape)) void (^b)(void));
void takesSwiftNoEscapeBlock(void (^b)(void) SWIFT_NOESCAPE);

__attribute__((objc_root_class))
@interface Obj
- (void)callEscaping:(void (^)(void))b;
- (void)callNoEscape:(void (^)(void)) SWIFT_NOESCAPE b;
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on parameter 'x'; it only applies to a pointer, reference, class, struct, or union ('int' is invalid)}}
- (void)useValue:(int) SWIFT_NOESCAPE x;
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on Objective-C method 'run'; annotate its parameters instead}}
- (void)run SWIFT_NOESCAPE;
@end

//--- test.swift
import Blocks

func test(f: () -> Void, o: Obj) { // expected-note 2 {{parameter 'f' is implicitly non-escaping}}
  takesClangNoEscapeBlock(f)
  takesSwiftNoEscapeBlock(f)
  takesBlock(f) // expected-error {{passing non-escaping parameter 'f' to function expecting an '@escaping' closure}}
  o.callNoEscape(f)
  o.callEscaping(f) // expected-error {{passing non-escaping parameter 'f' to function expecting an '@escaping' closure}}
  o.useValue(42)
  o.run()
}
