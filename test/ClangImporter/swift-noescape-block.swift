// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -I %t%{fs-sep}Inputs -Xcc -fblocks %t%{fs-sep}test.swift \
// RUN:   -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}blocks.h
// RUN: %target-swift-frontend -typecheck -verify -I %t%{fs-sep}Inputs -Xcc -fblocks %t%{fs-sep}test-cxx.swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}blocks-cxx.h

// REQUIRES: objc_interop

// A block parameter annotated with SWIFT_NOESCAPE is imported as a
// non-escaping closure, like one annotated with __attribute__((noescape)).

//--- Inputs/module.modulemap
module Blocks {
  header "blocks.h"
}
module BlocksCxx {
  header "blocks-cxx.h"
  requires cplusplus
}

//--- Inputs/blocks.h
#include <swift/bridging.h>

typedef void (^Block)(void);

void takesBlock(void (^b)(void));
void takesClangNoEscapeBlock(__attribute__((noescape)) void (^b)(void));
void takesSwiftNoEscapeBlock(void (^b)(void) SWIFT_NOESCAPE);

__attribute__((objc_root_class))
@interface Obj
- (void)callEscaping:(void (^)(void))b;
- (void)callNoEscape:(void (^)(void)) SWIFT_NOESCAPE b;
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on the type of parameter 'b'; write it between the parenthesized type and the parameter name instead}}
- (void)callNoEscapeInParens:(Block SWIFT_NOESCAPE)b;
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on parameter 'x'; it only applies to a pointer, class, struct, or union ('int' is invalid)}}
- (void)useValue:(int) SWIFT_NOESCAPE x;
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on 'run'; it only applies to function parameters}}
- (void)run SWIFT_NOESCAPE;
@end

//--- Inputs/blocks-cxx.h
#include <swift/bridging.h>

typedef void (^Block)(void);

// A reference to a block is not enough to make the block non-escaping, so
// SWIFT_NOESCAPE is not ignored there.
void takesBlockRef(const Block &b);
void takesSwiftNoEscapeBlockRef(const Block &b SWIFT_NOESCAPE);

//--- test.swift
import Blocks

func test(f: () -> Void, o: Obj) { // expected-note 3 {{parameter 'f' is implicitly non-escaping}}
  takesClangNoEscapeBlock(f)
  takesSwiftNoEscapeBlock(f)
  takesBlock(f) // expected-error {{passing non-escaping parameter 'f' to function expecting an '@escaping' closure}}
  o.callNoEscape(f)
  o.callEscaping(f) // expected-error {{passing non-escaping parameter 'f' to function expecting an '@escaping' closure}}
  o.callNoEscapeInParens(f) // expected-error {{passing non-escaping parameter 'f' to function expecting an '@escaping' closure}}
  o.useValue(42)
  o.run()
}

//--- test-cxx.swift
import BlocksCxx

func test(f: () -> Void) { // expected-note {{parameter 'f' is implicitly non-escaping}}
  takesSwiftNoEscapeBlockRef(f)
  takesBlockRef(f) // expected-error {{passing non-escaping parameter 'f' to function expecting an '@escaping' closure}}
}
