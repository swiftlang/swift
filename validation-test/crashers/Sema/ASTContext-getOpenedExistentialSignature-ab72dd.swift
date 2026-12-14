// {"kind":"typecheck","original":"a02d45fa","signature":"swift::ASTContext::getOpenedExistentialSignature(swift::Type)","signatureNext":"ProtocolCompositionType::getMinimalCanonicalType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b: a
  associatedtype c: a
}
protocol d {
  associatedtype b: d
  associatedtype c: d
  func e() -> a & d
}
