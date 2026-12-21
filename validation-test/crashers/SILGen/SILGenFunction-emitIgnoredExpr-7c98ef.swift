// {"kind":"emit-silgen","original":"c1c3ad82","signature":"swift::Lowering::SILGenFunction::emitIgnoredExpr(swift::Expr*)","signatureAssert":"Assertion failed: (addr.getType().isAddress() && \"resolving lvalue did not give an address\"), function emitAddressOfLValue","signatureNext":"StmtEmitter::visitBraceStmt"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
struct a {
  var b: Int
  var c: a {
    get {
    }
    _modify {
    }
  }
  mutating func d() {
    c.b
  }
}
