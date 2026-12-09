// {"kind":"typecheck","original":"a02d45fa","signature":"swift::rewriting::RequirementMachine::checkCompletionResult(swift::rewriting::CompletionResult) const","signatureNext":"AbstractGenericSignatureRequest::evaluate"}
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
