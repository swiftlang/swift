// {"kind":"typecheck","original":"b9c554ff","signature":"swift::rewriting::RewriteSystem::computeTypeDifference(swift::rewriting::Term, swift::rewriting::Symbol, swift::rewriting::Symbol, std::__1::optional<unsigned int>&, std::__1::optional<unsigned int>&)","signatureNext":"PropertyMap::unifyConcreteTypes"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
}
protocol c {
  associatedtype d
  var e : d
}
struct f : c {
  var
    e : some a
    struct g < h, i where i == h> {
      extension g where h == f.d, i == h.b {
      }
  }
}
