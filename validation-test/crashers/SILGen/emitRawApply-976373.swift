// {"kind":"emit-silgen","primaryIdx":0,"signature":"emitRawApply(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ManagedValue, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::CanTypeWrapper<swift::SILFunctionType>, swift::optionset::OptionSet<swift::ApplyFlags, unsigned char>, llvm::ArrayRef<swift::SILValue>, swift::SILValue, llvm::SmallVectorImpl<swift::SILValue>&, swift::Lowering::ExecutorBreadcrumb)","signatureAssert":"Assertion failed: (!!indirectErrorAddr == substFnConv.hasIndirectSILErrorResults()), function emitRawApply","signatureNext":"Lowering::SILGenFunction::emitBeginApply","splits":[53]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -primary-file %t/main.swift %t/x1.swift
//--- main.swift
func a<c: Error>(b: e, d: c) throws {
  try f(b, d)
}
//--- x1.swift
struct e {
}
func f<a>(_: e, _: a) throws(a) -> yield
String
