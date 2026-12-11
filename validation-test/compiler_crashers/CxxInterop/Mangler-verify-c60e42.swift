// {"extraArgs":["-cxx-interoperability-mode=default","-emit-clang-header-min-access","internal","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"8b116ee2","signature":"swift::Mangle::Mangler::verify(llvm::StringRef, swift::Mangle::ManglingFlavor)","signatureNext":"Mangle::ASTMangler::mangleEntity"}
// RUN: not --crash %target-swift-frontend -typecheck -cxx-interoperability-mode=default -emit-clang-header-min-access internal -emit-clang-header-path /dev/null %s
@available(SwiftStdlib 6.2, *)
struct a {
  var b: UInt64
  let c: InlineArray<0x7FFF_FFFF_FFFF_FFFF, ()>
}
