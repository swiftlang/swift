// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"typecheck","original":"2c87f560","signature":"swift::Mangle::Mangler::verify(llvm::StringRef, swift::Mangle::ManglingFlavor)","signatureNext":"OpaqueTypeDecl::getOpaqueReturnTypeIdentifier"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
protocol a
  typealias b = ()
  extension b {
    enum c<d {
      enum e
        func f(_: e ) -> some a
