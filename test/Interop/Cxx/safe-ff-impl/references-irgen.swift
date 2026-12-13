// The generated peer of a safe `@cxx @implementation` function takes a C++
// reference as the address of the object. It passes a `borrowing` object of
// a loadable type to the safe function by value, and any other object by its
// address. No macro plugin is needed.

// RUN: %target-swift-emit-ir \
// RUN:   -module-name main \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -Xcc -Wno-nullability-completeness \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s --check-prefixes=CHECK,CHECK-%target-abi

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_SafeForeignFunctionImpl

import References


// For a const reference the peer loads the value.

// void fillFrom(int *p, int n, const int &value);
// CHECK: define {{.*}}swiftcc void @"$s4main8fillFromyys4SpanVys11MutableCellVys5Int32VGG_AHtF"(ptr %0, i{{32|64}} %1, i32 %2)
// CHECK-SYSV-LABEL: define {{.*}}void @_Z8fillFromPiiRKi(ptr %0, i32 %1, ptr %2)
// CHECK-WIN-LABEL: define {{.*}}void @"?fillFrom@@YAXPEAHHAEBH@Z"(ptr %0, i32 %1, ptr %2)
// CHECK: call swiftcc void @"$s4main8fillFromyys4SpanVys11MutableCellVys5Int32VGG_AHtF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, i32 %{{[0-9]+}})
@unsafe @cxx @implementation
public func fillFrom(_ p: Span<MutableCell<CInt>>, _ value: borrowing CInt) {}

// For a reference that is not const the peer passes the address.

// void countInto(const int *p, int n, int &counter);
// CHECK: define {{.*}}swiftcc void @"$s4main9countIntoyys4SpanVys4CellVys5Int32VGG_AHztF"(ptr %0, i{{32|64}} %1, ptr noalias {{.*}}%2)
// CHECK-SYSV-LABEL: define {{.*}}void @_Z9countIntoPKiiRi(ptr %0, i32 %1, ptr %2)
// CHECK-WIN-LABEL: define {{.*}}void @"?countInto@@YAXPEBHHAEAH@Z"(ptr %0, i32 %1, ptr %2)
// CHECK: call swiftcc void @"$s4main9countIntoyys4SpanVys4CellVys5Int32VGG_AHztF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, ptr noalias {{.*}}%2)
@unsafe @cxx @implementation
public func countInto(_ p: Span<Cell<CInt>>, _ counter: inout CInt) {}

// A class behind the reference.

// int sumWith(const int *p, int n, const Pair &pair);
// CHECK: define {{.*}}swiftcc i32 @"$s4main7sumWithys5Int32Vs4SpanVys4CellVyADGG_So4PairVtF"(ptr %0, i{{32|64}} %1, i{{32|64}} %2
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z7sumWithPKiiRK4Pair(ptr %0, i32 %1, ptr %2)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?sumWith@@YAHPEBHHAEBUPair@@@Z"(ptr %0, i32 %1, ptr %2)
// CHECK: call swiftcc i32 @"$s4main7sumWithys5Int32Vs4SpanVys4CellVyADGG_So4PairVtF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}
@unsafe @cxx @implementation
public func sumWith(_ p: Span<Cell<CInt>>, _ pair: borrowing Pair) -> CInt { 0 }

// void minMax(const int *p, int n, Pair &result);
// CHECK: define {{.*}}swiftcc void @"$s4main6minMaxyys4SpanVys4CellVys5Int32VGG_So4PairVztF"(ptr %0, i{{32|64}} %1, ptr noalias {{.*}}%2)
// CHECK-SYSV-LABEL: define {{.*}}void @_Z6minMaxPKiiR4Pair(ptr %0, i32 %1, ptr %2)
// CHECK-WIN-LABEL: define {{.*}}void @"?minMax@@YAXPEBHHAEAUPair@@@Z"(ptr %0, i32 %1, ptr %2)
// CHECK: call swiftcc void @"$s4main6minMaxyys4SpanVys4CellVys5Int32VGG_So4PairVztF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, ptr noalias {{.*}}%2)
@unsafe @cxx @implementation
public func minMax(_ p: Span<Cell<CInt>>, _ result: inout Pair) {}

// For a class that is not trivially copyable the peer passes the address.

// int sumTracked(const int *p, int n, const Tracked &tracked);
// CHECK: define {{.*}}swiftcc i32 @"$s4main10sumTrackedys5Int32Vs4SpanVys4CellVyADGG_So0C0VtF"(ptr %0, i{{32|64}} %1, ptr noalias {{.*}}%2)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z10sumTrackedPKiiRK7Tracked(ptr %0, i32 %1, ptr %2)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?sumTracked@@YAHPEBHHAEBVTracked@@@Z"(ptr %0, i32 %1, ptr %2)
// CHECK: call swiftcc i32 @"$s4main10sumTrackedys5Int32Vs4SpanVys4CellVyADGG_So0C0VtF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, ptr noalias {{.*}}%2)
@unsafe @cxx @implementation
public func sumTracked(
  _ p: Span<Cell<CInt>>, _ tracked: borrowing Tracked
) -> CInt { 0 }

// A foreign reference type is the object, with either reference.

// int sumNode(const int *p, int n, const Node &node);
// CHECK: define {{.*}}swiftcc i32 @"$s4main7sumNodeys5Int32Vs4SpanVys4CellVyADGG_So0C0VtF"(ptr %0, i{{32|64}} %1, ptr %2)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z7sumNodePKiiRK4Node(ptr %0, i32 %1, ptr %2)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?sumNode@@YAHPEBHHAEBUNode@@@Z"(ptr %0, i32 %1, ptr %2)
// CHECK: call swiftcc i32 @"$s4main7sumNodeys5Int32Vs4SpanVys4CellVyADGG_So0C0VtF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, ptr %2)
@cxx @implementation
public func sumNode(_ p: Span<Cell<CInt>>, _ node: borrowing Node) -> CInt { 0 }

// void storeNode(const int *p, int n, Node &node);
// CHECK: define {{.*}}swiftcc void @"$s4main9storeNodeyys4SpanVys4CellVys5Int32VGG_So0C0VtF"(ptr %0, i{{32|64}} %1, ptr %2)
// CHECK-SYSV-LABEL: define {{.*}}void @_Z9storeNodePKiiR4Node(ptr %0, i32 %1, ptr %2)
// CHECK-WIN-LABEL: define {{.*}}void @"?storeNode@@YAXPEBHHAEAUNode@@@Z"(ptr %0, i32 %1, ptr %2)
// CHECK: call swiftcc void @"$s4main9storeNodeyys4SpanVys4CellVys5Int32VGG_So0C0VtF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, ptr %2)
@cxx @implementation
public func storeNode(_ p: Span<Cell<CInt>>, _ node: Node) {}

// A pointer behind the reference.

// int firstAfter(const int *p, int n, const int *const &cursor);
// CHECK: define {{.*}}swiftcc i32 @"$s4main10firstAfterys5Int32Vs4SpanVys4CellVyADGG_SPyADGtF"(ptr %0, i{{32|64}} %1, ptr %2)
// CHECK-SYSV-LABEL: define {{.*}}i32 @_Z10firstAfterPKiiRKS0_(ptr %0, i32 %1, ptr %2)
// CHECK-WIN-LABEL: define {{.*}}i32 @"?firstAfter@@YAHPEBHHAEBQEBH@Z"(ptr %0, i32 %1, ptr %2)
// CHECK: call swiftcc i32 @"$s4main10firstAfterys5Int32Vs4SpanVys4CellVyADGG_SPyADGtF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, ptr %{{[0-9]+}})
@unsafe @cxx @implementation
public func firstAfter(
  _ p: Span<Cell<CInt>>, _ cursor: borrowing UnsafePointer<CInt>
) -> CInt { 0 }

// void advance(const int *p, int n, const int *&cursor);
// CHECK: define {{.*}}swiftcc void @"$s4main7advanceyys4SpanVys4CellVys5Int32VGG_SPyAHGztF"(ptr %0, i{{32|64}} %1, ptr noalias {{.*}}%2)
// CHECK-SYSV-LABEL: define {{.*}}void @_Z7advancePKiiRS0_(ptr %0, i32 %1, ptr %2)
// CHECK-WIN-LABEL: define {{.*}}void @"?advance@@YAXPEBHHAEAPEBH@Z"(ptr %0, i32 %1, ptr %2)
// CHECK: call swiftcc void @"$s4main7advanceyys4SpanVys4CellVys5Int32VGG_SPyAHGztF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, ptr noalias {{.*}}%2)
@unsafe @cxx @implementation
public func advance(
  _ p: Span<Cell<CInt>>, _ cursor: inout UnsafePointer<CInt>
) {}

// Two references, implemented under another Swift name.

// void scaleInto(const int *p, int n, const int &factor, int &result);
// CHECK: define {{.*}}swiftcc void @"$s4main5scale_2by4intoys4SpanVys4CellVys5Int32VGG_A2JztF"(ptr %0, i{{32|64}} %1, i32 %2, ptr noalias {{.*}}%3)
// CHECK-SYSV-LABEL: define {{.*}}void @_Z9scaleIntoPKiiRS_Ri(ptr %0, i32 %1, ptr %2, ptr %3)
// CHECK-WIN-LABEL: define {{.*}}void @"?scaleInto@@YAXPEBHHAEBHAEAH@Z"(ptr %0, i32 %1, ptr %2, ptr %3)
// CHECK: call swiftcc void @"$s4main5scale_2by4intoys4SpanVys4CellVys5Int32VGG_A2JztF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, i32 %{{[0-9]+}}, ptr noalias {{.*}}%3)
@unsafe @cxx(scaleInto) @implementation
public func scale(
  _ p: Span<Cell<CInt>>, by factor: borrowing CInt, into result: inout CInt
) {}

// A member of a namespace, a static method and instance methods.

extension Maths {
  // void Maths::sumInto(const int *p, int n, int &result);
  // CHECK-SYSV-LABEL: define {{.*}}void @_ZN5Maths7sumIntoEPKiiRi(ptr %0, i32 %1, ptr %2)
  // CHECK-WIN-LABEL: define {{.*}}void @"?sumInto@Maths@@YAXPEBHHAEAH@Z"(ptr %0, i32 %1, ptr %2)
  // CHECK: call swiftcc void @"$sSo5MathsO4mainE7sumIntoyys4SpanVys4CellVys5Int32VGG_AJztFZ"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, ptr noalias {{.*}}%2)
  // CHECK: define {{.*}}swiftcc void @"$sSo5MathsO4mainE7sumIntoyys4SpanVys4CellVys5Int32VGG_AJztFZ"(ptr %0, i{{32|64}} %1, ptr noalias {{.*}}%2)
  @unsafe @cxx @implementation
  public static func sumInto(_ p: Span<Cell<CInt>>, _ result: inout CInt) {}
}

extension Accumulator {
  // static void Accumulator::reset(const int *p, int n, Accumulator &accumulator);
  // CHECK-SYSV-LABEL: define {{.*}}void @_ZN11Accumulator5resetEPKiiRS_(ptr %0, i32 %1, ptr %2)
  // CHECK-WIN-LABEL: define {{.*}}void @"?reset@Accumulator@@SAXPEBHHAEAU1@@Z"(ptr %0, i32 %1, ptr %2)
  // CHECK: call swiftcc void @"$sSo11AccumulatorV4mainE5resetyys4SpanVys4CellVys5Int32VGG_ABztFZ"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, ptr noalias {{.*}}%2)
  // CHECK: define {{.*}}swiftcc void @"$sSo11AccumulatorV4mainE5resetyys4SpanVys4CellVys5Int32VGG_ABztFZ"(ptr %0, i{{32|64}} %1, ptr noalias {{.*}}%2)
  @unsafe @cxx @implementation
  public static func reset(
    _ p: Span<Cell<CInt>>, _ accumulator: inout Accumulator
  ) {}

  // int Accumulator::scaled(const int *p, int n, const int &factor) const;
  // CHECK-SYSV-LABEL: define {{.*}}i32 @_ZNK11Accumulator6scaledEPKiiRS0_(ptr %0, ptr %1, i32 %2, ptr %3)
  // CHECK-WIN-LABEL: define {{.*}}i32 @"?scaled@Accumulator@@QEBAHPEBHHAEBH@Z"(ptr %0, ptr %1, i32 %2, ptr %3)
  // CHECK: call swiftcc i32 @"$sSo11AccumulatorV4mainE6scaledys5Int32Vs4SpanVys4CellVyAFGG_AFtF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, i32 %{{[0-9]+}}, i32 %{{[0-9]+}})
  // CHECK: define {{.*}}swiftcc i32 @"$sSo11AccumulatorV4mainE6scaledys5Int32Vs4SpanVys4CellVyAFGG_AFtF"(ptr %0, i{{32|64}} %1, i32 %2, i32 %3)
  @unsafe @cxx @implementation
  public func scaled(
    _ p: Span<Cell<CInt>>, _ factor: borrowing CInt
  ) -> CInt { 0 }

  // void Accumulator::drain(const int *p, int n, Accumulator &other);
  // CHECK-SYSV-LABEL: define {{.*}}void @_ZN11Accumulator5drainEPKiiRS_(ptr %0, ptr %1, i32 %2, ptr %3)
  // CHECK-WIN-LABEL: define {{.*}}void @"?drain@Accumulator@@QEAAXPEBHHAEAU1@@Z"(ptr %0, ptr %1, i32 %2, ptr %3)
  // CHECK: call swiftcc void @"$sSo11AccumulatorV4mainE5drainyys4SpanVys4CellVys5Int32VGG_ABztF"(ptr %{{[0-9]+}}, i{{32|64}} %{{[0-9]+}}, ptr noalias {{.*}}%3, ptr noalias {{.*}}swiftself {{.*}}%0)
  // CHECK: define {{.*}}swiftcc void @"$sSo11AccumulatorV4mainE5drainyys4SpanVys4CellVys5Int32VGG_ABztF"(ptr %0, i{{32|64}} %1, ptr noalias {{.*}}%2, ptr noalias {{.*}}swiftself {{.*}}%3)
  @unsafe @cxx @implementation
  public mutating func drain(
    _ p: Span<Cell<CInt>>, _ other: inout Accumulator
  ) {}
}
