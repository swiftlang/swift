// Cell and MutableCell globals with @section get constant initialization.
// RUN: %target-swift-frontend -typecheck -verify %s -parse-as-library
// RUN: %target-swift-frontend -emit-ir %s -parse-as-library -DNO_ERRORS -Onone | %FileCheck %s
// RUN: %target-swift-frontend -emit-ir %s -parse-as-library -DNO_ERRORS -O | %FileCheck %s

// Constant initialization of cells relies on the serialized body of Cell.init
// being optimized, which is not the case with a debug stdlib.
// REQUIRES: optimized_stdlib

// Cells may be mutated outside of Swift, so even a `let` is emitted as a
// writable global rather than a constant.

func foo() {}

// CHECK: @"$s11SectionCell4cells0B0VySiGvp" = {{.*}}global %TSi <{ {{i64|i32}} 42 }>, section "mysection"
@section("mysection") let cell: Cell<Int> = Cell(42)

// CHECK: @"$s11SectionCell7mutables07MutableB0VySiGvp" = {{.*}}global %TSi <{ {{i64|i32}} 17 }>, section "mysection"
@section("mysection") let mutable = MutableCell<Int>(17)

// CHECK: @"$s11SectionCell4flags0B0VySbGvp" = {{.*}}global %TSb <{ i1 true }>, section "mysection"
@section("mysection") let flag = Cell(true)

// CHECK: @"$s11SectionCell6doubles0B0VySdGvp" = {{.*}}global %TSd <{ double 2.500000e+00 }>, section "mysection"
@section("mysection") let double = Cell(2.5)

// CHECK: @"$s11SectionCell5tuples0B0VySi_SbtGvp" = {{.*}}global <{ %TSi, %TSb }> <{ %TSi <{ {{i64|i32}} 1 }>, %TSb zeroinitializer }>, section "mysection"
@section("mysection") let tuple = Cell((1, false))

// CHECK: @"$s11SectionCell7cFuncPts0B0VyyyXCGvp" = {{.*}}global ptr @"$s11SectionCell3fooyyFTo{{(\.ptrauth)?}}", section "mysection"
@section("mysection") let cFuncPt = Cell<@convention(c) () -> Void>(foo)

// CHECK: @"$s11SectionCell11inlineArrays07MutableB0Vys06InlineD0Vy$1_SiGGvp" = {{.*}}global %"Ts11InlineArrayVy$1_SiG" <{ [2 x %TSi] [%TSi <{ {{i64|i32}} 6 }>, %TSi <{ {{i64|i32}} 7 }>] }>, section "mysection"
@available(SwiftStdlib 6.2, *)
@section("mysection") let inlineArray = MutableCell<InlineArray<2, Int>>([6, 7])

#if !NO_ERRORS
let nonConstant = 42

// The value stored in the cell must itself be a constant expression.
@section("mysection") let badValue = Cell(nonConstant)
// expected-error@-1{{unable to resolve variable reference in a literal expression}}
@section("mysection") let badOperator = Cell(1 + 1)
// expected-error@-1{{unsupported operator in a literal expression}}
@section("mysection") let badString = Cell("hello")
// expected-error@-1{{unsupported type in a literal expression}}
@section("mysection") let badOptional: Cell<Int?> = Cell(1)
// expected-error@-1{{unsupported type in a literal expression}}

// Not yet supported: Swift function values (storing them maximally
// abstracted needs a reabstraction thunk), metatypes (not supported in any
// static initializer), and nested cells (initialized by a move from a
// temporary).
struct S {
  static func f() {}
}
@section("mysection") let badFunc = Cell(foo)
// expected-error@-1{{unsupported type in a literal expression}}
@section("mysection") let badStaticFunc = Cell(S.f)
// expected-error@-1{{unsupported type in a literal expression}}
@section("mysection") let badClosure = Cell({ })
// expected-error@-1{{unsupported type in a literal expression}}
@section("mysection") let badMetatype = Cell(S.self)
// expected-error@-1{{unsupported type in a literal expression}}
@section("mysection") let badNested = MutableCell(Cell(3))
// expected-error@-1{{unsupported type in a literal expression}}

// Other initializers and functions returning cells are still rejected.
func makeCell() -> Cell<Int> { Cell(0) }
@section("mysection") let badCall = makeCell()
// expected-error@-1{{not supported in a literal expression}}

struct Wrapper: ~Copyable {
  var cell: Cell<Int>
}
@section("mysection") let badWrapper = Wrapper(cell: Cell(0))
// expected-error@-1{{not supported in a literal expression}}
#endif
