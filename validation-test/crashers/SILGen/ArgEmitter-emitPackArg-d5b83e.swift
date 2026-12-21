// {"kind":"emit-silgen","signature":"(anonymous namespace)::ArgEmitter::emitPackArg(llvm::MutableArrayRef<swift::Lowering::ArgumentSource>, swift::Lowering::AbstractionPattern)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ArgEmitter::emitPreparedArgs"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
@available(SwiftStdlib 6.0, *)
struct a<each b> {
  init(c: repeat each b) {
  }
}
@available(SwiftStdlib 6.0, *)
struct d<each e> {
  init() {
    let f = a<repeat a<each e>>.init
  }
}
