// {"kind":"emit-silgen","original":"2fa3b070","signature":"swift::Lowering::PackGeneratorRef::VTableImpl<(anonymous namespace)::ResultPlanner::InnerPackResultGenerator>::vtable::'lambda'(void*)::__invoke(swift::Lowering::PackGeneratorRef::VTableImpl<(anonymous namespace)::ResultPlanner::InnerPackResultGenerator>::vtable)","signatureAssert":"Assertion failed: (innerResult.isPack()), function addInnerIndirectPackResultTemporary","signatureNext":"Lowering::ExpandedTupleInputGenerator::ExpandedTupleInputGenerator"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
  associatedtype b
  var c: b {
    borrow
  }
}
@available(SwiftStdlib 6.0, *)
struct d<each e>: a {
  var c: (repeat each e)
}
