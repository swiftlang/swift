// {"extraArgs":["-g","-emit-clang-header-min-access","internal"],"kind":"emit-irgen","original":"04d54c9d","signature":"(anonymous namespace)::IRGenDebugInfoImpl::getOrCreateType(swift::irgen::DebugTypeInfo, llvm::DIScope*)","signatureAssert":"Assertion failed: (CachedTy == DITy && \"conflicting types for one UID\"), function getOrCreateType","signatureNext":"IRGenDebugInfoImpl::createType"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -g -emit-clang-header-min-access internal %s
protocol a: ~Copyable {
}
func c(b: a & Copyable) {
}
