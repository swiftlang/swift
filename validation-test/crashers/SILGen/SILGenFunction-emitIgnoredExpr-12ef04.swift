// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitIgnoredExpr(swift::Expr*)","signatureAssert":"Assertion failed: (addr.getType().isAddress() && \"resolving lvalue did not give an address\"), function emitAddressOfLValue","signatureNext":"RValueEmitter::visitAssignExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a {
  var b: Int?
}
class c {
  var f = a()
}
func d<each e>(g: c?, elems: repeat each e) {
  _ = g!.f.b!
}
