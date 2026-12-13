// {"extraArgs":["-enable-experimental-feature","CoroutineAccessors","-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","original":"fd357561","signature":"swift::lowerAddress(swift::SILPassManager*, swift::SILFunction*)","signatureNext":"SILPassManager::runPassOnFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature CoroutineAccessors -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_CoroutineAccessors
// REQUIRES: swift_feature_NewMoveChecker
protocol a {
  associatedtype b
  var c: b {
    get
  }
}
protocol d: a {
}
class e<f>: d {
  var c: (f, f) {
  }
}
struct g<j: a> {
  var k: j.b {
    borrow {
    }
  }
}
struct h<j: e<f>, f> {
  var l: g<j>
  var i: (f, f) {
    yielding borrow {
      yield l.k
    }
  }
}
