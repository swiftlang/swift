// {"kind":"typecheck","signature":"swift::ActorIsolation::getActor() const","signatureAssert":"Assertion failed: (getKind() == ActorInstance || getKind() == GlobalActor), function getActor","signatureNext":"maybeAddIsolatedDeinitFixIt"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a actor b {
  nonisolated let c = a()
  deinit {
    {
      c
    }
  }
}
