// {"extraArgs":["-experimental-skip-all-function-bodies","-experimental-lazy-typecheck","-emit-objc-header-path","/dev/null"],"kind":"typecheck","signature":"void llvm::function_ref<void ((anonymous namespace)::ReferencedTypeFinder&, swift::TypeDecl const*)>::callback_fn<(anonymous namespace)::ModuleWriter::writeFunc(swift::FuncDecl const*)::'lambda'((anonymous namespace)::ReferencedTypeFinder&, swift::TypeDecl const*)>(long, (anonymous namespace)::ReferencedTypeFinder&, swift::TypeDecl const*)","signatureAssert":"Assertion failed: (false && \"unknown local type decl\"), function forwardDeclareType","signatureNext":"ReferencedTypeFinder::visitNominalType"}
// RUN: not --crash %target-swift-frontend -typecheck -experimental-skip-all-function-bodies -experimental-lazy-typecheck -emit-objc-header-path /dev/null %s
public struct a {
}
@_cdecl("h")
public func h(i: a) {
}
