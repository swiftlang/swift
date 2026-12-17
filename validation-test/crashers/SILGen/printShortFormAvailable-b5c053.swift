// {"kind":"emit-silgen","original":"dab132e4","signature":"printShortFormAvailable(swift::Decl const*, llvm::ArrayRef<swift::SemanticAvailableAttr>, swift::ASTPrinter&, swift::PrintOptions const&, bool)","signatureAssert":"Assertion failed: (introduced), function printShortFormAvailable","signatureNext":"DeclAttribute::printImpl"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
struct a {
}
@_specialize(availability:macOS 10.50, iOS ;where b == a) func c<b>(d: b) {
}
