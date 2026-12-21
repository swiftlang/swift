// {"kind":"emit-sil","signature":"swift::AccessSummaryAnalysis::getFunctionInfo(swift::SILFunction*)","signatureAssert":"Assertion failed: ((!isNonEscapingClosure(F->getLoweredFunctionType()) || PM->isInCurrentClosureGroup(F)) && \"access summary reads a body outside the group\"), function getFunctionInfo","signatureNext":"AccessSummaryAnalysis::getOrCreateSummary"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
class a<b> {
  var c: b {
  }
}
enum i<b> {
  case d(b)
}
func e<b>(f: sending a<b>) {
  func g(h: i<b> = .d(f.c)) {
  }
  g()
}
