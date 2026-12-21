// {"kind":"typecheck","signature":"swift::constraints::FunctionTypeMismatch::FunctionTypeMismatch(swift::constraints::Solution const&, swift::ContextualTypePurpose, swift::Type, swift::Type, llvm::ArrayRef<unsigned int>, swift::constraints::ConstraintLocator*)","signatureAssert":"Assertion failed: (getFromType()->is<AnyFunctionType>() && getToType()->is<AnyFunctionType>()), function FunctionTypeMismatch","signatureNext":"AllowFunctionTypeMismatch::coalesceAndDiagnose"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a < b, c {
  typealias d = b typealias e =
      c class f<b, c> : a<b, c> class g<h, i> : f<(h, i), c> {
    j = d->e class g<h> : f<(h, i), c> {
      func k() {
        j = d->e
