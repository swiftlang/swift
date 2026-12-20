// {"kind":"typecheck","original":"464e3a68","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (convertTy->castTo<MetatypeType>() ->getInstanceType() ->isExactSuperclassOf(selfTy->getMetatypeInstanceType())), function buildSelfReference"}
// RUN: not --crash %target-swift-frontend -typecheck %s
extension {
func a() {
class b < c {
class var d : Int {}
} class e : b {
class var d : Int {
didSet
