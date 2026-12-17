// {"extraArgs":["-experimental-skip-non-inlinable-function-bodies-without-types"],"kind":"emit-silgen","original":"feffc1e0","signature":"swift::Lowering::SILGenFunction::emitRValueForNonMemberVarDecl(swift::SILLocation, swift::ConcreteDeclRef, swift::CanType, swift::AccessSemantics, swift::Lowering::SGFContext)","signatureAssert":"Assertion failed: (values.size() == getRValueSize(type)), function RValue","signatureNext":"RValueEmitter::visitDeclRefExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -experimental-skip-non-inlinable-function-bodies-without-types %s
@available(SwiftStdlib 5.9, *)
typealias a<each b, c, d> = (repeat (each b, c, d))
@available(SwiftStdlib 5.9, *)
struct e<each b> {
  typealias i<each c, d> = (repeat a<repeat each b, each c, d>)
}
@available(SwiftStdlib 5.9, *)
func f<each b, each c, d>(
  j: (repeat each b),
  g: (repeat each c),
  h: d,
  o: Bool
) -> e<repeat each b>.i<repeat each c, d>
@available(SwiftStdlib 5.9, *)
func k(p: Bool) {
  let l = 1
  let q = l
  struct n {
  }
  let m = q
  do {
    let r = f(j: (1, ""), g: (true, 2.5), h: m, o: p)
    r
  }
}
