// {"kind":"emit-silgen","signature":"swift::Lowering::ParamLowering::claimParams(swift::Lowering::AbstractionPattern, llvm::ArrayRef<swift::AnyFunctionType::Param>, swift::ForeignInfo const&)","signatureAssert":"Assertion failed: (count <= Params.size()), function claimParams","signatureNext":"Lowering::CallSite::emit"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
struct a<c> {
  var d: c
}
func e<each c>(b: a<(repeat each c) -> Int>, f: repeat each c) {
  b.d(repeat each f)
}
