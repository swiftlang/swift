// {"kind":"emit-silgen","signature":"swift::Lowering::RValue::extractElements(llvm::SmallVectorImpl<swift::Lowering::RValue>&) &&","signatureAssert":"Assertion failed: (!tupleTy.containsPackExpansionType() && \"can't extract elements from tuples containing pack expansions \" \"right now\"), function extractElements","signatureNext":"RValueEmitter::visitDestructureTupleExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a<b> {
  associatedtype b
}
func c<each d>(_: repeat each d) -> (a<Int>, repeat each d) {
}
func e<each d>(f: repeat each d) {
  let g: () -> (a, repeat each d) = {
    c(repeat each f)
  }
}
