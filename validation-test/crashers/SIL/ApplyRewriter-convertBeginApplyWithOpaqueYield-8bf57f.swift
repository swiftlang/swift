// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"45e261c6","signature":"(anonymous namespace)::ApplyRewriter::convertBeginApplyWithOpaqueYield()","signatureAssert":"Assertion failed: (!storage.storageAddress || storage.storageAddress == addr), function setStorageAddress","signatureNext":"DefRewriter::visitBeginApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
struct a<b> {
  var c: b {
    _read {
    }
  }
}
@available(SwiftStdlib 5.9, *)
struct d<e, each f> {
  var j: e
}
@available(SwiftStdlib 5.9, *)
enum g<e> {
  case k
  case h(a<d<e>>)
  var i: e {
    _read {
      switch self {
      case .k:
        0
      case .h(let l):
        l.c
      }
    }
  }
}
