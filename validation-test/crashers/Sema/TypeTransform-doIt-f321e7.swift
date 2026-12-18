// {"extraArgs":["-enable-experimental-feature","Lifetimes"],"kind":"typecheck","signature":"swift::Type llvm::function_ref<swift::Type (unsigned int)>::callback_fn<swift::TypeTransform<(anonymous namespace)::TypeSimplifier>::doIt(swift::Type, swift::TypePosition)::'lambda0'(unsigned int)>(long, unsigned int)","signatureAssert":"Assertion failed: (targetIndex == params.size() && \"invalid lifetime dependence target\"), function operator()","signatureNext":"filterEscapableLifetimeDependencies"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
struct a: ~Escapable {
    b<c, each d>(
      e: UnsafePointer<c>
      f: Int, g: c, repeat each d
    )
    -> a
  func h(e: UnsafePointer<Int>) {
    b(e: e
    f
    : 4, g : 99
