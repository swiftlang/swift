// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitIgnoredExpr(swift::Expr*)","signatureAssert":"Assertion failed: (addr.getType().isAddress() && \"resolving lvalue did not give an address\"), function emitAddressOfLValue","signatureNext":"StmtEmitter::visitBraceStmt"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
struct a<b> {
  var d: b {
    borrow {
    }
    nonmutating mutate {
    }
  }
}
struct e {
}
func f(c: a<e>) {
  c.d
}
