// {"kind":"typecheck","original":"8b1eb34e","signature":"swift::constraints::MissingArgumentsFailure::forFixIt(llvm::raw_svector_ostream&, swift::AnyFunctionType::Param const&) const","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"MissingArgumentsFailure::diagnoseAsError"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
func a($b: @autoclosure () -> String  Double)
a(
