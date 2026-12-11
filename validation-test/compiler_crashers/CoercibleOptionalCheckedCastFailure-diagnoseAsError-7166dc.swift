// {"kind":"typecheck","signature":"swift::constraints::CoercibleOptionalCheckedCastFailure::diagnoseAsError()","signatureNext":"AllowCheckedCastCoercibleOptionalType::diagnose"}
// RUN: not --crash %target-swift-frontend -typecheck %s
func f(x: Int??.Type) {
  x as! Int.Type?
}
