// RUN: %target-swift-frontend %s -emit-ir -O -solver-disable-diagnose-valid-salvage | %FileCheck %s
// RUN: %target-typecheck-verify-swift -solver-enable-diagnose-valid-salvage


// When no witness methods are called on pack elements, all pack code can be fully eliminated.
// CHECK: define {{.*}} { i32, ptr, double } @"$s19pack_specialization8copyPack2xsxxQp_txxQp_tRvzlFs5Int32V_SPys5Int16VGSdQP_Tg5Tf8xx_n"(i32 %0, ptr %1, double %2)
// CHECK-NEXT: entry:
// CHECK-NEXT: insertvalue
// CHECK-NEXT: insertvalue
// CHECK-NEXT: insertvalue
// CHECK-NEXT: ret { i32, ptr, double }
@inline(never)
func copyPack<each A>(xs: repeat each A) -> (repeat each A) {
  return (repeat each xs);
}

public func copyPackCaller(two: UnsafePointer<Int16>) -> (Int32, UnsafePointer<Int16>, Double) {
  return copyPack(xs: 1, two, 3.0)
}

// With open_pack_element elimination, witness methods on pack elements resolve
// to concrete types, enabling full devirtualization and optimization.
// CHECK:       define {{.*}} i32 @"$s19pack_specialization11addTogether2xsxxQp_txxQp_tRvzSjRzlFs5Int32V_QP_Tg5Tf8xx_n"(i32 %0)
// CHECK-NEXT:  entry:
// CHECK-NOT:     call {{.*}} @"$ss18AdditiveArithmeticP1poiyxx_xtFZTj"
// CHECK:         call { i32, i1 } @llvm.sadd.with.overflow.i32(i32 %0, i32 %0)
// CHECK:         ret i32
@inline(never)
func addTogether<each A: Numeric>(xs: repeat each A) -> (repeat each A) {
  return (repeat (each xs + each xs))
}

public func addTogetherCaller() -> Int32 {
  // This is only diagnosed when we RUN with -solver-enable-diagnose-valid-salvage.
  return addTogether(xs: 1)
  // expected-error@-1 {{failed to produce diagnostic for expression; please submit a bug report}}
}

// Dependent/member types (e.g. each T.IntegerLiteralType) must also resolve to
// concrete types when the open_pack_element is eliminated.
// CHECK-LABEL: define {{.*}} double @"$s19pack_specialization8addOneTo4argsxxQp_txxQp_tRvzSjRzlFSd_QP_Tg5Tf8xx_n"(double %0) {{.*}} {
// CHECK-NEXT:  entry:
// CHECK-NOT:     call{{.*}}@"$ss18AdditiveArithmeticP1poiyxx_xtFZTj"
// CHECK:         [[RESULT:%[0-9]+]] = fadd double %0, 1.000000e+00
// CHECK:         ret double
// CHECK: }

// CHECK-LABEL: define {{.*}} { i32, double, i8 } @"$s19pack_specialization8addOneTo4argsxxQp_txxQp_tRvzSjRzlFs5Int32V_Sds4Int8VQP_Tg5Tf8xx_n"(i32 %0, double %1, i8 %2) {{.*}} {
// CHECK:         @llvm.sadd.with.overflow.i32(i32 %0, i32 1)
// CHECK:         @llvm.sadd.with.overflow.i8(i8 %2, i8 1)
// CHECK:         fadd double %1, 1.000000e+00
// CHECK: }
@inline(never)
func addOneTo<each T: Numeric>(args arg: repeat each T) -> (repeat each T) {
  return (repeat 1 + each arg)
}

public func addOneToCaller(y: Double) -> Double {
  return addOneTo(args: y)
}

public func addOneToMultiCaller(x: Int32, y: Double, z: Int8) -> (Int32, Double, Int8) {
  return addOneTo(args: x, y, z)
}

// Iterating over multiple packs simultaneously.
// CHECK: define {{.*}} @"$s19pack_specialization8zipPacks2xs2zsx_q_txQp_txxQp_q_xQptRvzRv_SzRzq_RhzSzR_r0_lFs5Int32V_s6UInt32VQP_s4Int8V_s5Int16VQPTg5Tf8xxx_n"(i32 %0, i32 %1, i8 %2, i16 %3)
// CHECK-NOT: alloca
// CHECK:   shl nsw i16 %3, 1
// CHECK:   shl nuw i32 %1, 1
// CHECK:   shl nsw i8 %2, 1
// CHECK:   shl nsw i32 %0, 1
// CHECK: }
@inline(never)
func zipPacks<each A: BinaryInteger, each B: BinaryInteger>(xs: repeat each A, zs: repeat each B) -> (repeat (each A, each B)) {
  return (repeat (each xs * 2, each zs * 2))
}

public func zipAddPacksCaller(x: Int32, y: UInt32, a: Int8, b: Int16)
  -> ((Int32, Int8), (UInt32, Int16)) {
  return zipPacks(xs: x, y, zs: a, b)
}

// When applying a generic function to each element of a pack, the callee can be
// specialized if the (variadic generic) caller is specialized.
func numericOp<T: BinaryInteger>(_ x: T) -> T {
  if x <= 1 {
    return x
  } else {
    let (p, q) = numericLoop(x - 1, x - 2)
    return p + q
  }
}

// CHECK:       define {{.*}} @"$s19pack_specialization11numericLoopyxxQp_txxQpRvzSzRzlFs5Int32V_ADQP_Tg5Tf8xx_n"(i32 %0, i32 %1) {{.*}} {
// CHECK-NOT:     alloca
// CHECK:         add nsw i32 %0
// CHECK-NEXT:    add nsw i32 %0
// CHECK-NEXT:    tail call {{.*}} @"$s19pack_specialization11numericLoopyxxQp_txxQpRvzSzRzlFs5Int32V_ADQP_Tg5Tf8xx_n"
// CHECK:         tail call { i32, i1 } @llvm.sadd.with.overflow.i32
// CHECK-NOT:     alloca
// CHECK:         add nsw i32 %1
// CHECK-NEXT:    add nsw i32 %1
// CHECK-NEXT:    tail call {{.*}} @"$s19pack_specialization11numericLoopyxxQp_txxQpRvzSzRzlFs5Int32V_ADQP_Tg5Tf8xx_n"
// CHECK:         tail call { i32, i1 } @llvm.sadd.with.overflow.i32
// CHECK:       }
@inline(never)
func numericLoop<each T: BinaryInteger>(_ xs: repeat each T) -> (repeat each T) {
  return (repeat numericOp(each xs))
}

// CHECK: define {{.*}} @"$s19pack_specialization15callNumericLoops5Int32V_ADtyF"() {{.*}} {
// CHECK: tail call
// CHECK: }
public func callNumericLoop() -> (Int32, Int32) {
  numericLoop(39, 39)
}

// Issue #82000: Combining pointers and parameter packs.

public func applyPointer<each T>(input: repeat UnsafePointer<each T>, op: (repeat each T) -> Int32) -> Int32 {
  op(repeat (each input).pointee)
}

// CHECK:      define {{.*}} i32 @"$s19pack_specialization4tests5Int32VyF"() {{.*}} {
// CHECK-NEXT: entry:
// CHECK-NEXT:   ret i32 54
// CHECK-NEXT: }
public func test() -> Int32 {
    withUnsafePointer(to: 27) {
        applyPointer(input: $0, $0) { ($0 + $1) }
    }
}

public func applyDirect<each T>(input: repeat each T, op: (repeat each T) -> Int32) -> Int32 {
  op(repeat (each input))
}

// CHECK:      define {{.*}} i32 @"$s19pack_specialization10testDirects5Int32VyF"() {{.*}} {
// CHECK-NEXT: entry:
// CHECK-NEXT:   ret i32 54
// CHECK-NEXT: }
public func testDirect() -> Int32 {
    applyDirect(input: 27, 27) { ($0 + $1) }
}

// rdar://178048566: Two variables with different type but same scope

public protocol P { var n: Int { get } }
public struct A: P {
  public var n: Int
  public init(_ n: Int) { self.n = n }
}
public struct B: P {
  public var n: Int
  public init(_ n: Int) { self.n = n }
}

@inline(never)
public func sum<each T: P>(_ xs: repeat each T) -> Int {
  var total = 0
  for x in repeat each xs { total += x.n }
  return total
}

@inline(never)
public func driver(_ a: A, _ b: B) -> Int { sum(a, b) }

// rdar://182236134: @inline(always) generates worse parameter pack assembly
@available(anyAppleOS 26.0, *)
public protocol VectorArithmetic {
    mutating func scale(by rhs: Double)
}

@available(anyAppleOS 26.0, *)
public extension VectorArithmetic {
    func scaled(by rhs: Double) -> Self {
        var result = self
        result.scale(by: rhs)
        return result
    }
}

@available(anyAppleOS 26.0, *)
public struct AnimatableValues<each Value: VectorArithmetic>: VectorArithmetic {
    public var value: (repeat each Value)

    @inline(always)
    public mutating func scale(by rhs: Double) {
        value = (repeat (each value).scaled(by: rhs))
    }
}

@available(anyAppleOS 26.0, *)
extension Double: VectorArithmetic {
    public mutating func scale(by rhs: Double) { self *= rhs }
}

// CHECK: define {{.*}} { double, double } @"$s19pack_specialization26scaledParameterPackInlined_2byAA16AnimatableValuesVySd_SdQPGAFn_SdtF"(double %0, double %1, double %2) {{.*}} {
// CHECK-NEXT: entry:
// CHECK-NEXT:   %3 = fmul double %0, %2
// CHECK-NEXT:   %4 = fmul double %1, %2
// CHECK-NEXT:   %5 = insertvalue { double, double } undef, double %3, 0
// CHECK-NEXT:   %6 = insertvalue { double, double } %5, double %4, 1
// CHECK-NEXT:   ret { double, double } %6
// CHECK-NEXT: }
@available(anyAppleOS 26.0, *)
public func scaledParameterPackInlined(_ lhs: consuming AnimatableValues<Double, Double>, by rhs: Double) -> AnimatableValues<Double, Double> {
    lhs.scale(by: rhs)
    return lhs
}
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -emit-ir -O -solver-disable-diagnose-valid-salvage > /dev/null
