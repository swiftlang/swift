// {"frontendArgs":["-typecheck"],"kind":"custom","signature":"swift::ProtocolConformanceRef llvm::function_ref<swift::ProtocolConformanceRef (swift::InFlightSubstitution&, swift::Type, swift::ProtocolDecl*)>::callback_fn<(anonymous namespace)::Generalizer::getGeneralizationSubstitutions()::'lambda'(swift::InFlightSubstitution&, swift::Type, swift::ProtocolDecl*)>(long, swift::InFlightSubstitution&, swift::Type, swift::ProtocolDecl*)","signatureAssert":"Assertion failed: (it != substConformances.end()), function operator()","signatureNext":"InFlightSubstitution::lookupConformance"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  struct b<d> {
    class c<e> {
      func
        f(g: c & a)
    }
  }
}
