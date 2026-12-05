// {"kind":"typecheck","signature":"swift::SubstitutionMap::Storage::Storage(swift::GenericSignature, llvm::ArrayRef<swift::Type>, llvm::ArrayRef<swift::ProtocolConformanceRef>)","signatureAssert":"Assertion failed: (replacementTypes.size() == getNumReplacementTypes()), function Storage","signatureNext":"SubstitutionMap::Storage::get"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a struct Outer {
struct Inner < b { make->some a func c : @_opaqueReturnTypeOf("$s4main5OuterV5InnerV4makeQryF", 0 d.d< String, Bool >
