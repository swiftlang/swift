// {"frontendArgs":["-typecheck"],"kind":"custom","signature":"getTypeForSymbolRange(swift::rewriting::Symbol const*, swift::rewriting::Symbol const*, llvm::ArrayRef<swift::GenericTypeParamType*>, swift::rewriting::PropertyMap const&)","signatureNext":"PropertyMap::getTypeForTerm"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  struct b<d> {
    class c<each e> {
      func
        f(g: c & a)
    }
  }
}
