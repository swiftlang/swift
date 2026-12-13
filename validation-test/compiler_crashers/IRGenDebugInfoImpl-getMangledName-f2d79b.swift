// {"extraArgs":["-g","-enable-experimental-feature","TupleConformances"],"kind":"emit-irgen","signature":"(anonymous namespace)::IRGenDebugInfoImpl::getMangledName(swift::irgen::DebugTypeInfo)","signatureNext":"IRGenDebugInfoImpl::getOrCreateType"}
// RUN: not --crash %target-swift-frontend -emit-irgen -g -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
public protocol a {
  associatedtype b
  func c() async -> b
}
typealias d<each e> = (repeat each e)
extension d: a where repeat each e: a {
  public typealias b = (repeat (each e).b)
  public func c() async -> b {
    (repeat await (each self).c())
  }
}
