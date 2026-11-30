// {"kind":"typecheck","original":"8b73c328","signature":"swift::rewriting::RewriteSystem::computeTypeDifference(swift::rewriting::Term, swift::rewriting::Symbol, swift::rewriting::Symbol, std::__1::optional<unsigned int>&, std::__1::optional<unsigned int>&)","signatureNext":"PropertyMap::unifyConcreteTypes"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a < each b> {
  func c < d, e, each f where d == a<repeat (each f , e)>,
  d == a<repeat (Int, each f)>>()
}
