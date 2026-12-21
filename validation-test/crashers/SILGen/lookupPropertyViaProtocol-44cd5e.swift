// {"extraArgs":["-enable-experimental-feature","CoroutineAccessors"],"kind":"emit-silgen","signature":"lookupPropertyViaProtocol(swift::AbstractStorageDecl*&, swift::SubstitutionMap&, swift::AccessorKind)","signatureNext":"getOrCreateKeyPathSetter"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature CoroutineAccessors %s
// REQUIRES: swift_feature_CoroutineAccessors
protocol a {
  associatedtype b
  var c: b {
    yielding borrow
    yielding mutate
  }
}
func d<e, i>(f: (e) -> i) {
}
func g<e, h: a>(
  i: h
) where h == e {
  d(f: \h.c)
}
