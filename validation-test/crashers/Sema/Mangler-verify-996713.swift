// {"extraArgs":["-emit-api-descriptor-path","/dev/null","-enable-testing"],"kind":"typecheck","original":"efe3ad5f","signature":"swift::Mangle::Mangler::verify(llvm::StringRef, swift::Mangle::ManglingFlavor)","signatureNext":"IRGenMangler::manglePropertyDescriptor"}
// RUN: not --crash %target-swift-frontend -typecheck -emit-api-descriptor-path /dev/null -enable-testing %s
@available(SwiftStdlib 6.2, *)
struct a {
  var b: InlineArray<9_223_372_036_854_775_807, Int>
}
