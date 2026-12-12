#ifndef TEST_INTEROP_OBJC_IMPLEMENTATION_IN_SWIFT_CELLS_H
#define TEST_INTEROP_OBJC_IMPLEMENTATION_IN_SWIFT_CELLS_H

#import <Foundation/Foundation.h>
#include <ptrcheck.h>

NS_ASSUME_NONNULL_BEGIN

// `__single` pointer parameters of Objective-C methods, implemented as
// `borrowing MutableCell<T>` (`T *`) and `borrowing Cell<T>` (`const T *`).

struct Vec2 {
  int x;
  int y;
};

@interface Counter : NSObject
@property int value;
- (instancetype)initWithSeed:(int *__single)seed;
- (void)addTwice:(int *__single)x y:(int *__single)y;
- (void)copyFrom:(const int *__single)src to:(int *__single)dst;
// Reads `self.value` around a store through `x`.
- (void)addValueTwice:(int *__single)x;
- (void)movePoint:(struct Vec2 *__single)p by:(int)delta;
// The error parameter is not a Swift parameter.
- (BOOL)addTwiceChecked:(int *__single)x
                      y:(int *__single)y
                  error:(NSError *_Nullable *_Nullable)error;
+ (void)classAddTwice:(int *__single)x y:(int *__single)y;
@end

// A function implemented by a top-level `@objc @implementation`.
void topAddTwice(int *__single x, int *__single y);

// Parameters that a cell does or doesn't implement.
@interface CellShapes : NSObject
// An error parameter that isn't last stays a parameter.
- (BOOL)errorFirst:(NSError *_Nullable *_Nullable)error
              then:(int *__single)x;
- (void)consuming:(int *__single)x;
- (void)plain:(int *)x;
- (void)nullable:(int *__single _Nullable)x;
- (void)constMismatch:(const int *__single)x mutable:(int *__single)y;
- (void)addAsync:(int *__single)x
    completionHandler:(void (^)(int))completionHandler;
@end

NS_ASSUME_NONNULL_END

#endif
