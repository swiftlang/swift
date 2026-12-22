// {"kind":"emit-sil","signature":"swift::SILValueOwnershipChecker::checkValueWithoutLifetimeEndingUses(llvm::ArrayRef<swift::Operand*>, llvm::ArrayRef<swift::Operand*>)","signatureNext":"SILValueOwnershipChecker::checkUses"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
@propertyWrapper
struct a<b> {
  var wrappedValue: b
  init(wrappedValue: @autoclosure () -> b) {
    self.wrappedValue = wrappedValue()
  }
  var projectedValue: a {
    self
  }
  init(projectedValue: a) {
    self = projectedValue
  }
}
func c<d>(@a e: d) {
}
func f(
  g: Int
) {
  c(e: g)
}
