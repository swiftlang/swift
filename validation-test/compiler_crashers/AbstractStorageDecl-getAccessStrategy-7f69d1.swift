// {"extraArgs":["-enable-library-evolution"],"kind":"typecheck","original":"2cc3f5c7","signature":"swift::AbstractStorageDecl::getAccessStrategy(swift::AccessSemantics, swift::AccessKind, swift::ModuleDecl*, swift::ResilienceExpansion, std::__1::optional<std::__1::pair<swift::SourceRange, swift::DeclContext const*>>, bool) const","signatureNext":"AbstractStorageDecl::isAccessedViaPhysicalStorage"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-library-evolution %s
@abi(let a) public var a {
  didSet
}
