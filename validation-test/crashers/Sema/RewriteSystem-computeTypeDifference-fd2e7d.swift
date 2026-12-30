// {"kind":"typecheck","original":"ab1e7c34","signature":"swift::rewriting::RewriteSystem::computeTypeDifference(swift::rewriting::Term, swift::rewriting::Symbol, swift::rewriting::Symbol, std::__1::optional<unsigned int>&, std::__1::optional<unsigned int>&)","signatureNext":"PropertyMap::unifyConcreteTypes"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b where b == @Sendable () async -> Int
  func > where b ==
  @Sendable
  ()->Int
