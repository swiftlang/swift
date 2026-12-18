// {"kind":"typecheck","signature":"swift::TypeBase::getSuperclassForDecl(swift::ClassDecl const*, bool)","signatureAssert":"Assertion failed: (nominalDecl && \"expected nominal type here\"), function getSuperclassForDecl","signatureNext":"TypeChecker::substMemberTypeWithBase"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
class a<b {
  struct c
  }
  protocol
    d
  {
    associatedtype b
    associatedtype e: a<b>
  }
  protocol f: d
    protocol g: f
      struct h<each i: g { j { repeat(each i).e.c(
