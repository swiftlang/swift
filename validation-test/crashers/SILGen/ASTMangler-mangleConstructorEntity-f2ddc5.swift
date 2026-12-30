// {"extraArgs":["-O"],"kind":"emit-silgen","original":"a5c9dd68","signature":"swift::Mangle::ASTMangler::mangleConstructorEntity(swift::ConstructorDecl const*, bool, swift::Mangle::ASTMangler::SymbolKind)","signatureNext":"SILDeclRef::mangle"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -O %s
@available(SwiftStdlib 6.2, *)
struct a {
  var b: [0x7FFF_FFFF_FFFF_FFFF of (UInt8, Int) -> Int]
  func c() {
    a(
      b: .init(repeating: {
        d, e in
        e
      }
      ))
  }
}
