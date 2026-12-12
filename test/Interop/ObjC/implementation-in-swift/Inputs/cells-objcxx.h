#ifndef TEST_INTEROP_OBJC_IMPLEMENTATION_IN_SWIFT_CELLS_OBJCXX_H
#define TEST_INTEROP_OBJC_IMPLEMENTATION_IN_SWIFT_CELLS_OBJCXX_H

#import <Foundation/Foundation.h>
#include <ptrcheck.h>
#include <swift/bridging>

struct SWIFT_SHARED_REFERENCE(retainNode, releaseNode) Node {
  int value;
};
void retainNode(Node *_Nonnull);
void releaseNode(Node *_Nonnull);

NS_ASSUME_NONNULL_BEGIN

// Objective-C++ methods: a cell implements a `__single` pointer, but not a C++
// reference.
@interface ObjCxxCells : NSObject
- (void)addTwice:(int *__single)x y:(int *__single)y;
- (void)addTwiceRef:(int &)x y:(int &)y;
- (void)copyRef:(const int &)src to:(int &)dst;
- (void)addFrom:(int *__single)x node:(Node *)node; // expected-note {{'x' declared as a '__single' pointer here}}
- (void)unsafeAddFrom:(int *__single)x node:(Node *)node;
@end

NS_ASSUME_NONNULL_END

extern "C" void topRef(int &x);

#endif
