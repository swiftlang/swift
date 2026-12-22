// {"kind":"emit-irgen","signature":"clang::CodeGen::ConstantInitFuture llvm::function_ref<clang::CodeGen::ConstantInitFuture (swift::irgen::ConstantInitBuilder&)>::callback_fn<swift::irgen::emitExtendedExistentialTypeShape(swift::irgen::IRGenModule&, swift::irgen::ExtendedExistentialTypeShapeInfo const&)::$_0>(long, swift::irgen::ConstantInitBuilder&)","signatureAssert":"Assertion failed: (reqHeader.GenericPackArguments.empty() && \"Generic parameter packs should not ever appear here\"), function operator()","signatureNext":"IRGenModule::getAddrOfLLVMVariable"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
protocol P<A> {
  associatedtype A
}
@available(SwiftStdlib 5.9, *)
class C<each U> {
}
@available(SwiftStdlib 5.9, *)
func g() {
  print((any C<Int> & P<Int>).self)
}
