// {"kind":"typecheck","signature":"swift::OpaqueResultTypeRequest::evaluate(swift::Evaluator&, swift::ValueDecl*) const","signatureAssert":"Assertion failed: (OpaqueReturnTypeReprs.empty() || OpaqueReturnTypeReprs.size() == OpaqueInterfaceGenericSignature.getInnermostGenericParams().size()), function OpaqueTypeDecl","signatureNext":"OpaqueResultTypeRequest::OutputType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b: c
  protocol c<d {
    associatedtype d: a
    associatedtype e
    func f -> e
  }
  struct i: a {
    typealias b = g
    func h -> some c<i>
    struct g: c {
      f->some
        c<i>
