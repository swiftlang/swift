// {"kind":"emit-silgen","original":"91c200e2","signature":"swift::ValueDecl::getLocalDiscriminator() const","signatureAssert":"Assertion failed: (LocalDiscriminator != InvalidDiscriminator), function getLocalDiscriminator","signatureNext":"Mangle::ASTMangler::appendDeclName"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
struct a {
  init() {
    @abi(func b(c: () -> Void, d: () -> Void))
    func
      e(c: () -> Void, d: () -> Void)
    {
    }
  }
}
