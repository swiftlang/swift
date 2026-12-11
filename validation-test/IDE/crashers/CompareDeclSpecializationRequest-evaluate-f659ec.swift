// {"kind":"complete","original":"3a9a209d","signature":"swift::CompareDeclSpecializationRequest::evaluate(swift::Evaluator&, swift::DeclContext*, swift::ValueDecl*, swift::ValueDecl*, bool, bool, bool, bool) const::$_4::operator()(swift::AnyFunctionType::Param const&, swift::AnyFunctionType::Param const&) const","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"InputMatcher::match"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
struct a: ExpressibleByStringInterpolation { stringInterpolation: b
struct b: StringInterpolationProtocol {
appendInterpolation(c: @autoclosure d)
appendInterpolation( computed e a = """
Lazy \()Conditional 0
#^COMPLETE7^#0\(Stringrepeating = #^COMPLETE9^# count spaces var )\0\0\0\n\0"
"""
