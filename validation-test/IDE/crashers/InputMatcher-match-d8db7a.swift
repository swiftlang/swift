// {"kind":"complete","original":"8264c594","signature":"(anonymous namespace)::InputMatcher::match(int, std::__1::function<bool (unsigned int, unsigned int)>)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"CompareDeclSpecializationRequest::evaluate"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
enum a {
  static  b<c>(action: @autoclosure d) throws(c
  func b(e: @autoclosure () -> Int = b #^^#
