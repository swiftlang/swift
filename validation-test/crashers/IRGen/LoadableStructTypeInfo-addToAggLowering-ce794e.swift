// {"extraArgs":["-enable-experimental-feature","RawLayout"],"kind":"emit-irgen","signature":"(anonymous namespace)::LoadableStructTypeInfo::addToAggLowering(swift::irgen::IRGenModule&, clang::CodeGen::swiftcall::SwiftAggLowering&, swift::irgen::Size) const","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"NativeConventionSchema::NativeConventionSchema"}
// RUN: not --crash %target-swift-frontend -emit-irgen -enable-experimental-feature RawLayout %s
// REQUIRES: swift_feature_RawLayout
struct a {
}
@available(SwiftStdlib 6.3, *)
@_rawLayout(likeArrayOf: b, count: c) struct j<b, let c: Int>: ~Copyable {
}
@available(SwiftStdlib 6.3, *)
struct d<e, let f: Int>: ~Copyable {
  var g: j<e, f>
}
@available(SwiftStdlib 6.3, *)
func h(i: consuming d<a, 0>) {
}
