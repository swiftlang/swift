// {"extraArgs":["-enable-sil-opaque-values","-experimental-skip-non-inlinable-function-bodies-without-types","-enable-library-evolution"],"kind":"emit-sil","original":"4e65e105","signature":"swift::SILValueOwnershipChecker::isCompatibleDefUse(swift::Operand*, swift::ValueOwnershipKind)","signatureNext":"SILValueOwnershipChecker::gatherUsers"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -experimental-skip-non-inlinable-function-bodies-without-types -enable-library-evolution %s
public protocol a {
}
@available(SwiftStdlib 5.9, *)
struct b<each c>: a {
  var d: (repeat each c)
  init(_: repeat each c)
}
@available(SwiftStdlib 5.9, *)
public class e {
  public var f: some a = b("")
}
