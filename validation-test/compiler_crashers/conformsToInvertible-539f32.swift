// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"emit-silgen","signature":"conformsToInvertible(swift::CanType, swift::InvertibleProtocolKind)","signatureNext":"TypeBase::computeInvertibleConformances"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
protocol a {
}
typealias b<each c> = (repeat each c)
extension b: a where repeat each c: a {
  var count: Int {
  }
}
