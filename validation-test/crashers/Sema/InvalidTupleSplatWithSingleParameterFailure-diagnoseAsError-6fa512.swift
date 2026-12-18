// {"kind":"typecheck","original":"d8b8882c","signature":"swift::constraints::InvalidTupleSplatWithSingleParameterFailure::diagnoseAsError()","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"AllowTupleSplatForSingleParameter::diagnose"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a < each b { init( c: (repeat each b d: ( = var e = a< >(c: 0 f
