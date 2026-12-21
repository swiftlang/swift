// {"kind":"emit-silgen","signature":"(anonymous namespace)::PatternMatchEmission::emitGuardBranch(swift::SILLocation, swift::Expr*, std::__1::function<void (swift::SILLocation)> const&, (anonymous namespace)::ClauseRow const&, llvm::ArrayRef<swift::Lowering::ConsumableManagedValue>)","signatureAssert":"Assertion failed: (!hasCleanup()), function getUnmanagedValue","signatureNext":"PatternMatchEmission::emitDispatch"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func a<b>(c: (b)?, d: borrowing Bool) {
  switch c {
  case let e where d:
    e
  case .some:
    1
  case .none:
    0
  }
}
