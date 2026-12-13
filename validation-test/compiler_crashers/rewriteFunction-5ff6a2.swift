// {"extraArgs":["-enable-experimental-feature","BuiltinModule","-enable-experimental-feature","Lifetimes"],"kind":"emit-irgen","signature":"rewriteFunction((anonymous namespace)::StructLoweringState&, (anonymous namespace)::LoadableStorageAllocation&)","signatureNext":"LoadableByAddress::run"}
// RUN: not --crash %target-swift-frontend -emit-irgen -enable-experimental-feature BuiltinModule -enable-experimental-feature Lifetimes %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
// REQUIRES: swift_feature_Lifetimes
import Builtin
@available(SwiftStdlib 6.3, *)
struct a<let c: Int, d> {
  var e: Builtin.FixedArray<c, d>
}
@available(SwiftStdlib 6.3, *)
struct f<let c: Int, d>: ~Escapable {
  let b: Builtin.Borrow<a<c, d>>
  var g: a<c, d> {
    borrow {
      Builtin.dereferenceBorrow(b)
    }
  }
}
