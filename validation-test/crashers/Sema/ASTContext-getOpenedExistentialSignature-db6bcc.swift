// {"kind":"typecheck","original":"6670fa4c","signature":"swift::ASTContext::getOpenedExistentialSignature(swift::Type)","signatureNext":"ProtocolCompositionType::getMinimalCanonicalType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b: a
}
protocol c {
  associatedtype b: c
  func d(a  & c)
