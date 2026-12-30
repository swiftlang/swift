// {"extraArgs":["-enable-library-evolution","-package-name","Pkg"],"kind":"emit-silgen","original":"645a0485","signature":"(anonymous namespace)::ArgEmitter::emitPackArg(llvm::MutableArrayRef<swift::Lowering::ArgumentSource>, swift::Lowering::AbstractionPattern)","signatureAssert":"Assertion failed: (arg.isExpr() && \"emitting a non-expression pack expansion\"), function emitPackExpansionIntoPack","signatureNext":"ArgEmitter::emitPreparedArgs"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -package-name Pkg %s
public
  struct a
{
  package subscript<each b>(c: repeat each b, d d: a) -> Int {
    get {
    }
    set {
    }
  }
}
