// {"extraArgs":["-enable-sil-opaque-values","-experimental-skip-non-inlinable-function-bodies-without-types"],"kind":"emit-sil","original":"e672aefe","signature":"swift::SILValueOwnershipChecker::isCompatibleDefUse(swift::Operand*, swift::ValueOwnershipKind)","signatureNext":"SILValueOwnershipChecker::gatherNonGuaranteedUsers"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values -experimental-skip-non-inlinable-function-bodies-without-types %s
protocol a {
  associatedtype b
  var c: b {
    borrow
    mutate
  }
}
protocol d: a {
}
struct e<f>: d {
  var c: f {
    borrow {
    }
    mutate {
    }
  }
}
