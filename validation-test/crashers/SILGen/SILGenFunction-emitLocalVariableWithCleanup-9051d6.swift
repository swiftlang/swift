// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitLocalVariableWithCleanup(swift::VarDecl*, std::__1::optional<swift::MarkUninitializedInst::Kind>, unsigned int, bool)","signatureAssert":"Assertion failed: (!SGF.VarLocs.count(decl) && \"Already have an entry for this decl?\"), function LocalVariableInitialization","signatureNext":"Lowering::SILGenFunction::emitInitializationForVarDecl"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a {
  var b: [Int] {
    func c(
      d: () -> Int = { [weak self] in
        self?.b.count ?? 0
      }
    ) {
    }
  }
}
