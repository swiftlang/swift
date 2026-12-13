// {"kind":"emit-irgen","signature":"(anonymous namespace)::IRGenSILFunction::emitSILFunction()","signatureNext":"IRGenModule::emitSILFunction"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
@available(SwiftStdlib 6.0, *)
struct a<each b> {
  func c<each d>(e: Any, f: repeat each d) {
    e is a<Self>
  }
}
