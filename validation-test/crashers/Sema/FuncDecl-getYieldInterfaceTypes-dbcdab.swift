// {"kind":"typecheck","signature":"swift::FuncDecl::getYieldInterfaceTypes(llvm::SmallVectorImpl<swift::AnyFunctionType::Yield>&) const","signatureAssert":"Assertion failed: (yieldList && \"coroutines should specify yield list\"), function getYieldInterfaceTypes","signatureNext":"InterfaceTypeRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck %s
@yield_once func f() {
}
