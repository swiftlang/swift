// {"kind":"emit-sil","original":"ffee11d4","signature":"addCompensatingDestroys(swift::SSAPrunedLiveness&, swift::PrunedLivenessBoundary&, swift::SILValue)","signatureNext":"Implementation::cleanup"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null %s
struct a: ~Copyable {
}
struct b: ~Copyable {
  var c: a
  var d: a?
  subscript(e: Bool) -> a? {
    _read {
      if e {
        let f = c
        yield d
      }
    }
  }
}
