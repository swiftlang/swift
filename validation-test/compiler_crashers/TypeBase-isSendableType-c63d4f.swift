// {"kind":"typecheck","original":"9668ae50","signature":"swift::TypeBase::isSendableType()","signatureNext":"getActorIsolationForReference"}
// RUN: not --crash %target-swift-frontend -typecheck %s
func a<b: ~Copyable>() {
  @_nonSendable class c {
    let d: c {
      d
    }
  }
}
