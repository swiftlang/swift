// {"kind":"typecheck","signature":"swift::constraints::CoercibleOptionalCheckedCastFailure::diagnoseForcedCastExpr() const","signatureNext":"CoercibleOptionalCheckedCastFailure::diagnoseAsError"}
// RUN: not --crash %target-swift-frontend -typecheck %s
func f(x: Int??.Type) {
  x as! Int.Type?
}
