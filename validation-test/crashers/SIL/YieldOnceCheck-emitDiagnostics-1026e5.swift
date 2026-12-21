// {"kind":"emit-sil","original":"db564e26","signature":"(anonymous namespace)::YieldOnceCheck::emitDiagnostics((anonymous namespace)::YieldOnceCheck::YieldError&, swift::SILFunction&, swift::BasicBlockData<(anonymous namespace)::YieldOnceCheck::BBState, 32u>&)","signatureAssert":"Assertion failed: (noYieldTarget), function emitDiagnostics","signatureNext":"YieldOnceCheck::run"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null %s
class a {
  var b: a
  var c: a
  init() {
  }
  var d: a {
    _read {
      for e in 0..<1 {
        if let c {
          yield b
        }
      }
    }
  }
}
