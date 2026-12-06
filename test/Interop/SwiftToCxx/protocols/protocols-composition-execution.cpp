// RUN: %empty-directory(%t)

// RUN: %target-swift-frontend %S/Inputs/protocols-composition.swift -module-name Compositions -clang-header-expose-decls=all-public -typecheck -verify -emit-clang-header-path %t/compositions.h -cxx-interoperability-mode=upcoming-swift -enable-experimental-feature CxxExistentialInterop

// RUN: %target-interop-build-clangxx -std=c++17 -c %s -I %t -o %t/compositions-execution.o
// RUN: %target-interop-build-swift %S/Inputs/protocols-composition.swift -o %t/compositions-execution -Xlinker %t/compositions-execution.o -module-name Compositions -Xfrontend -entry-point-function-name -Xfrontend swiftMain

// RUN: %target-codesign %t/compositions-execution
// RUN: %target-run %t/compositions-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxExistentialInterop

// End-to-end test: Swift functions that take and return single-protocol
// and composition existentials, called from C++ via generated thunks,
// including narrowing conversions on composition wrappers.

#include <cassert>
#include <cstdio>
#include "compositions.h"

int main() {
    // Test 1: drawTwice(any Drawable) existential parameter.
    {
        auto w = Compositions::Widget::init(7);
        Compositions::Drawable drawable(w);
        swift::Int result = Compositions::drawTwice(drawable);
        printf("drawTwice() = %ld\n", result);
        assert(result == 14);  // 7 + 7
    }
// CHECK: drawTwice() = 14

    // Test 2: bestDrawable existential return picks the higher draw().
    {
        auto wa = Compositions::Widget::init(7);
        Compositions::Drawable a(wa);

        auto wb = Compositions::Widget::init(3);
        Compositions::Drawable b(wb);

        Compositions::Drawable best = Compositions::bestDrawable(a, b);
        swift::Int result = best.draw();
        printf("bestDrawable().draw() = %ld\n", result);
        assert(result == 7);  // a wins
    }
// CHECK-NEXT: bestDrawable().draw() = 7

    // Test 3: makeDrawableAndResizable() composition return + dispatch.
    {
        auto comp = Compositions::makeDrawableAndResizable();
        swift::Int drawResult = comp.draw();
        printf("comp.draw() = %ld\n", drawResult);
        assert(drawResult == 42);

        bool resizeResult = comp.resize(3);
        printf("comp.resize(3) = %s\n", resizeResult ? "true" : "false");
        assert(resizeResult == true);
    }
// CHECK-NEXT: comp.draw() = 42
// CHECK-NEXT: comp.resize(3) = true

    // Test 4: drawAndResize() composition parameter.
    {
        auto comp = Compositions::makeDrawableAndResizable();
        swift::Int result = Compositions::drawAndResize(comp);
        printf("drawAndResize() = %ld\n", result);
        assert(result == 43);  // draw()=42 + resize(to:3)=true=1
    }
// CHECK-NEXT: drawAndResize() = 43

    // Test 5: asDrawable() narrows the composition to Drawable.
    {
        auto comp = Compositions::makeDrawableAndResizable();
        Compositions::Drawable drawable = comp.asDrawable();
        swift::Int result = drawable.draw();
        printf("asDrawable().draw() = %ld\n", result);
        assert(result == 42);
    }
// CHECK-NEXT: asDrawable().draw() = 42

    // Test 6: asResizable() narrows the composition to Resizable.
    {
        auto comp = Compositions::makeDrawableAndResizable();
        Compositions::Resizable resizable = comp.asResizable();
        bool result = resizable.resize(3);
        printf("asResizable().resize(3) = %s\n", result ? "true" : "false");
        assert(result == true);
    }
// CHECK-NEXT: asResizable().resize(3) = true

    // Test 7: a narrowed Drawable feeds single-protocol dispatch.
    {
        auto comp = Compositions::makeDrawableAndResizable();
        Compositions::Drawable drawable = comp.asDrawable();
        swift::Int result = Compositions::drawTwice(drawable);
        printf("drawTwice(asDrawable()) = %ld\n", result);
        assert(result == 84);  // 42 + 42
    }
// CHECK-NEXT: drawTwice(asDrawable()) = 84

    // Test 8: composition copy preserves both witness tables.
    {
        auto comp = Compositions::makeDrawableAndResizable();
        auto copy(comp);
        printf("copy.draw() = %ld\n", copy.draw());
        printf("copy.resize(3) = %s\n", copy.resize(3) ? "true" : "false");
        assert(copy.draw() == 42);
        assert(copy.resize(3) == true);
    }
// CHECK-NEXT: copy.draw() = 42
// CHECK-NEXT: copy.resize(3) = true

    printf("done\n");
// CHECK-NEXT: done
    return 0;
}
