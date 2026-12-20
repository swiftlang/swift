// {"kind":"typecheck","original":"bd254bfb","signature":"(anonymous namespace)::TypePrinter::visitAnyFunctionTypeParams(llvm::ArrayRef<swift::AnyFunctionType::Param>, bool, bool, llvm::ArrayRef<swift::LifetimeDependenceInfo>)","signatureAssert":"Assertion failed: (flags.isSending() && \"Only valid when sending is enabled\"), function printParameterFlags","signatureNext":"AnyFunctionType::getParamListAsString"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
}
extension a {
  init(_: b , c: (sending b), _: b )
  struct d: a {
    typealias b = Any
    init(e: Any) {
      init(c: {
