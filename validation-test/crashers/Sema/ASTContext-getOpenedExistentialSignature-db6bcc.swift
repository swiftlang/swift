// {"kind":"typecheck","original":"6670fa4c","signature":"swift::ASTContext::getOpenedExistentialSignature(swift::Type)","signatureNext":"ProtocolCompositionType::getMinimalCanonicalType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b: a
}
protocol c {
  associatedtype b: c
  func d(_: a  & c)
