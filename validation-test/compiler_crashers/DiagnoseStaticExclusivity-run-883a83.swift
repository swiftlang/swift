// {"extraArgs":["-enable-experimental-feature","Lifetimes"],"kind":"emit-sil","signature":"(anonymous namespace)::DiagnoseStaticExclusivity::run()","signatureAssert":"Assertion failed: (Ptr != End && \"dereferencing end() iterator\"), function operator*","signatureNext":"SILPassManager::runTransformBody"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
struct a<b>: ~Copyable {
  var c: b
}
struct d<b>: ~Escapable {
}
enum e<b>: ~Copyable {
  case i(a<b>)
  case j
}
func f<b>(_: borrowing a<b>) -> d<b> {
}
func g<b>(h: borrowing e<b>) -> d<b>? {
  switch h {
  case .i(let k):
    return f(k)
  case .j:
    return nil
  }
}
