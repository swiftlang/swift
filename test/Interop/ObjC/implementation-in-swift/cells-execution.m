// Objective-C calls `@objc @implementation`s with cell parameters, passing
// aliasing pointers, and gets the Objective-C result from each.

// RUN: %empty-directory(%t)
// RUN: %target-clang -fobjc-arc -c %s -I %S/Inputs -o %t/cells-execution-main.o
// RUN: %target-build-swift \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -module-name CellsExecution \
// RUN:   -parse-as-library \
// RUN:   -import-objc-header %S/Inputs/cells.h \
// RUN:   -Xlinker %t/cells-execution-main.o \
// RUN:   %S/Inputs/cells-execution.swift \
// RUN:   -o %t/cells-execution
// RUN: %target-codesign %t/cells-execution
// RUN: %target-run %t/cells-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: stdlib_6_2_runtime

#import <objc/runtime.h>
#include <stdio.h>
#include <string.h>

#import "cells.h"

void swiftCallers(void);

// The same declarations, for clang's type encodings.
@protocol CounterEncodings
- (instancetype)initWithSeed:(int *__single)seed;
- (void)addTwice:(int *__single)x y:(int *__single)y;
- (void)copyFrom:(const int *__single)src to:(int *__single)dst;
- (void)movePoint:(struct Vec2 *__single)p by:(int)delta;
- (int)readNullable:(const int *__single _Nullable)p;
- (void)bumpNullable:(int *__single _Nullable)p;
- (BOOL)addTwiceChecked:(int *__single)x
                      y:(int *__single)y
                  error:(NSError *_Nullable *_Nullable)error;
+ (void)classAddTwice:(int *__single)x y:(int *__single)y;
@end

static void checkEncoding(SEL sel, BOOL isInstance) {
  Method method = isInstance ? class_getInstanceMethod([Counter class], sel)
                             : class_getClassMethod([Counter class], sel);
  const char *ours = method_getTypeEncoding(method);
  const char *clang = protocol_getMethodDescription(
                          @protocol(CounterEncodings), sel, YES, isInstance)
                          .types;
  printf("%c%s: %s\n", isInstance ? '-' : '+', sel_getName(sel),
         ours && clang && !strcmp(ours, clang) ? "same encoding as clang"
                                               : "different encoding");
}

int main(void) {
  @autoreleasepool {
    Counter *c = [Counter new];

    int a = 1, b = 1;
    [c addTwice:&a y:&b];
    printf("addTwice(&a, &b): %d\n", a);
    // CHECK: addTwice(&a, &b): 3

    int v = 1;
    [c addTwice:&v y:&v];
    printf("addTwice(&v, &v): %d\n", v);
    // CHECK-NEXT: addTwice(&v, &v): 4

    int s = 7, d = 0;
    [c copyFrom:&s to:&d];
    printf("copyFrom(&s, &d): %d\n", d);
    // CHECK-NEXT: copyFrom(&s, &d): 14

    int t = 7;
    [c copyFrom:&t to:&t];
    printf("copyFrom(&t, &t): %d\n", t);
    // CHECK-NEXT: copyFrom(&t, &t): 28

    c.value = 5;
    int x = 1;
    [c addValueTwice:&x];
    printf("addValueTwice(&x): %d\n", x);
    // CHECK-NEXT: addValueTwice(&x): 11

    struct Vec2 p = {1, 2};
    [c movePoint:&p by:3];
    printf("movePoint(&p, 3): {%d, %d}\n", p.x, p.y);
    // CHECK-NEXT: movePoint(&p, 3): {4, 6}

    int n = 7;
    printf("readNullable(&n): %d\n", [c readNullable:&n]);
    // CHECK-NEXT: readNullable(&n): 7
    printf("readNullable(NULL): %d\n", [c readNullable:NULL]);
    // CHECK-NEXT: readNullable(NULL): -1
    [c bumpNullable:&n];
    [c bumpNullable:NULL];
    printf("bumpNullable(&n), bumpNullable(NULL): %d\n", n);
    // CHECK-NEXT: bumpNullable(&n), bumpNullable(NULL): 8

    int e = 1;
    NSError *error = nil;
    BOOL ok = [c addTwiceChecked:&e y:&e error:&error];
    printf("addTwiceChecked(&e, &e): %d, %s\n", e, ok ? "YES" : "NO");
    // CHECK-NEXT: addTwiceChecked(&e, &e): 4, YES

    int negative = -1;
    ok = [c addTwiceChecked:&e y:&negative error:&error];
    printf("addTwiceChecked(&e, &negative): %s, %s\n", ok ? "YES" : "NO",
           error.domain.UTF8String);
    // CHECK-NEXT: addTwiceChecked(&e, &negative): NO, negative

    int w = 1;
    [Counter classAddTwice:&w y:&w];
    printf("classAddTwice(&w, &w): %d\n", w);
    // CHECK-NEXT: classAddTwice(&w, &w): 4

    int seed = 4;
    Counter *seeded = [[Counter alloc] initWithSeed:&seed];
    printf("initWithSeed(&seed): %d, seed %d\n", seeded.value, seed);
    // CHECK-NEXT: initWithSeed(&seed): 10, seed 5

    int ta = 1, tb = 1;
    topAddTwice(&ta, &tb);
    printf("topAddTwice(&ta, &tb): %d\n", ta);
    // CHECK-NEXT: topAddTwice(&ta, &tb): 3

    int tv = 1;
    topAddTwice(&tv, &tv);
    printf("topAddTwice(&tv, &tv): %d\n", tv);
    // CHECK-NEXT: topAddTwice(&tv, &tv): 4

    fflush(stdout);
    swiftCallers();
    // CHECK-NEXT: Swift addTwice(&a, &b): 3
    // CHECK-NEXT: Swift addTwice(p, p): 4
    // CHECK-NEXT: Swift Counter(seed: &seed): 10, seed 5
    // CHECK-NEXT: Swift readNullable(nil): -1
    fflush(stdout);

    checkEncoding(@selector(initWithSeed:), YES);
    // CHECK-NEXT: -initWithSeed:: same encoding as clang
    checkEncoding(@selector(addTwice:y:), YES);
    // CHECK-NEXT: -addTwice:y:: same encoding as clang
    checkEncoding(@selector(copyFrom:to:), YES);
    // CHECK-NEXT: -copyFrom:to:: same encoding as clang
    checkEncoding(@selector(movePoint:by:), YES);
    // CHECK-NEXT: -movePoint:by:: same encoding as clang
    checkEncoding(@selector(readNullable:), YES);
    // CHECK-NEXT: -readNullable:: same encoding as clang
    checkEncoding(@selector(bumpNullable:), YES);
    // CHECK-NEXT: -bumpNullable:: same encoding as clang
    checkEncoding(@selector(addTwiceChecked:y:error:), YES);
    // CHECK-NEXT: -addTwiceChecked:y:error:: same encoding as clang
    checkEncoding(@selector(classAddTwice:y:), NO);
    // CHECK-NEXT: +classAddTwice:y:: same encoding as clang
  }
  return 0;
}
