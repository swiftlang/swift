// {"kind":"emit-silgen","original":"9da4254f","signature":"swift::Mangle::Mangler::verify(llvm::StringRef, swift::Mangle::ManglingFlavor)","signatureNext":"Mangle::ASTMangler::mangleInitializerEntity"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
@available(SwiftStdlib 6.2, *)
struct a {
  var b: InlineArray<0x7FFF_FFFF_FFFF_FFFF, Int> = .init(repeating: 1)
}
