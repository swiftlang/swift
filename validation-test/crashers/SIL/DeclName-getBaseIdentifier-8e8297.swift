// {"extraArgs":["-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","original":"615d63e1","signature":"swift::DeclName::getBaseIdentifier() const","signatureAssert":"Assertion failed: (!isSpecial() && \"Cannot retrieve identifier from special names\"), function getIdentifier","signatureNext":"$s9Optimizer14diagnosticName33_37F74AEB78D1EE057A48DC509A08A3E7LL2ofSo5swiftO10IdentifierV4name_Sb10isAccessort3AST8FuncDeclC_tF"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
protocol a {
  associatedtype b
}
struct c<d, e> {
  var f: d
}
extension a {
  subscript<g>(h h: WritableKeyPath<b, g>) -> g {
  }
}
class d: a {
  typealias b = c<d, d>
  init() {
    self[h: \.f]
  }
  var i: b
}
