// {"frontendArgs":["-emit-silgen","-import-objc-header","%t/m.h"],"kind":"custom","signature":"swift::Lowering::ResultPlanBuilder::buildTopLevelResult(swift::Lowering::Initialization*, swift::SILLocation)","signatureAssert":"Assertion failed: (Ptr && \"Cannot dereference a null Type!\"), function operator->","signatureNext":"Lowering::ResultPlanBuilder::computeResultPlan"}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-silgen -import-objc-header %t/m.h %t/main.swift
// REQUIRES: objc_interop
//--- m.h
@interface NSError
- (id)f:(NSError **)e;
@end
//--- main.swift
func g(x: NSError) throws {
  try x.f()
}
