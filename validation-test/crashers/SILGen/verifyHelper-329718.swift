// {"kind":"emit-silgen","signature":"verifyHelper(llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::NullablePtr<swift::Lowering::SILGenFunction>)","signatureAssert":"Assertion failed: (*sameHaveCleanups == v.hasCleanup()), function verifyHelper","signatureNext":"Lowering::RValue::RValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b> {
  var c: (String, () -> b)
}
func d(
  e: Int,
  f: a<Int>
) {
  let g = [f]
  switch e {
  case 0:
    g[2].c
  default:
    let h: Int
  }
}
