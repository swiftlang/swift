// {"kind":"typecheck","original":"bd254bfb","signature":"(anonymous namespace)::TypePrinter::visitAnyFunctionTypeParams(llvm::ArrayRef<swift::AnyFunctionType::Param>, bool, bool, llvm::ArrayRef<swift::LifetimeDependenceInfo>)","signatureAssert":"Assertion failed: (flags.isSending() && \"Only valid when sending is enabled\"), function printParameterFlags","signatureNext":"AnyFunctionType::getParamListAsString"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
}
extension a {
  init(b , c: (sending b) b )
  struct d: a {
    typealias b = Any
    init(e: Any) {
      init(c: {
