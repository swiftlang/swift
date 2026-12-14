// {"kind":"emit-silgen","signature":"(anonymous namespace)::PatternMatchEmission::emitSpecializedDispatch((anonymous namespace)::ClauseMatrix&, llvm::ArrayRef<swift::Lowering::ConsumableManagedValue>, unsigned int&, unsigned int, std::__1::function<void (swift::SILLocation)> const&)","signatureAssert":"Assertion failed: (src.getType().isLoadableOrOpaque(SGF.F) && \"Should have a loadable value at this point\"), function emitCastOperand","signatureNext":"PatternMatchEmission::emitDispatch"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func a<b, c>(d: (b, Result<c, Error>, () -> Bool)) {
  switch d {
  case _:
    ""
  case is ():
    1
  }
}
