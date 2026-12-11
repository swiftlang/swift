// {"extraArgs":["-enable-experimental-feature","ReferenceBindings"],"kind":"emit-sil","signature":"(anonymous namespace)::ReferenceBindingTransformPass::run()","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"SILPassManager::runPassOnFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature ReferenceBindings %s
// REQUIRES: swift_feature_ReferenceBindings
struct a<b> {
  init(_: b) {
  }
  subscript(c: Int) -> b {
    _read {
    }
    _modify {
    }
  }
}
func d<e>(f: e, c: Int) {
  var g = a(f)
  do {
    inout h = g[c]
  }
}
