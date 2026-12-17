// {"extraArgs":["-enable-experimental-feature","Lifetimes"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitApplyOfLibraryIntrinsic(swift::SILLocation, swift::SILDeclRef, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::SGFContext)","signatureNext":"Lowering::SILGenFunction::emitThrow"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
protocol a: Error {
}
struct b: a {
  let c: String
  let line: Int
}
struct d<e: ~Escapable>: ~Escapable {
  var f: e
  var i: e {
    @_lifetime(copy self)
    borrow {
    }
  }
}
func g(h: Int) {
  var j = h
  let k = d(f: b(c: "", line: #line))
  do throws(a) {
    if j == 0 {
      throw k.i
    }
  } catch {
  }
}
