// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitIgnoredExpr(swift::Expr*)","signatureAssert":"Assertion failed: (addr.getType().isAddress() && \"resolving lvalue did not give an address\"), function emitAddressOfLValue","signatureNext":"Lowering::SILGenFunction::emitMetatypeOfValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a {
}
struct b {
  init(_: a) {
  }
  var c: a {
    _read {
    }
    _modify {
    }
  }
}
func d(e: a) {
  var f = b(e)
  type(of: f.c)
}
