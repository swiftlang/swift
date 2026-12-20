// {"kind":"typecheck","signature":"maybeFilterOutUnwantedDecls(llvm::TinyPtrVector<swift::ValueDecl*>, swift::DeclName, swift::optionset::OptionSet<swift::NominalTypeDecl::LookupDirectFlags, unsigned int>)","signatureAssert":"Assertion failed: (A && A->getMemberName().matchesRef(name)), function maybeFilterOutUnwantedDecls","signatureNext":"DirectLookupRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  func b()
  enum c: a {
    @_implements(a,b) init(d: e)
  }
}
