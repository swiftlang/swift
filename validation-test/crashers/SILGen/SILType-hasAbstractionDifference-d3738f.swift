// {"kind":"emit-silgen","original":"ca96fc66","signature":"swift::SILType::hasAbstractionDifference(swift::SILFunctionTypeRepresentation, swift::SILType)","signatureAssert":"Assertion failed: (getSILFunctionLanguage(rep) == SILFunctionLanguage::C || areOnlyAbstractionDifferent(ct1, ct2)), function hasAbstractionDifference","signatureNext":"ScalarResultPlan::finish"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
class a<b, c> {
  init(d: b = _playgroundPrintHook) {
  }
}
class e: a<Int, String> {
}
func g<b>(f: b) {
  e()
}
