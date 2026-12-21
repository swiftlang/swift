// {"kind":"typecheck","original":"e61d1199","signature":"swift::PackType::get(swift::ASTContext const&, llvm::ArrayRef<swift::Type>)","signatureAssert":"Assertion failed: (!eltTy->is<PackType>() && \"Cannot have pack directly inside another pack\"), function get","signatureNext":"TypeBase::getContextSubstitutions"}
// RUN: not --crash %target-swift-frontend -typecheck %s
actor a<each b {
    func c<each d>(_: repeat each b -> each d)
    -> (repeat each d)
    func e<g, f>(h: a<g>) -> f
  {
    h.c()
