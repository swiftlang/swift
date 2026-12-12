// {"kind":"typecheck","original":"a02d45fa","signature":"swift::ASTContext::getOpenedExistentialSignature(swift::Type)","signatureNext":"ProtocolCompositionType::getMinimalCanonicalType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b: a
}
protocol c {
  associatedtype b: c
  func d() -> a & c
}
