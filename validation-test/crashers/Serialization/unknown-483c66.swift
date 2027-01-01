// {"extraArgs":["-experimental-skip-all-function-bodies","-experimental-lazy-typecheck","-enable-experimental-feature","TupleConformances"],"kind":"emit-module","original":"0b69c735","signature":"unknown"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-skip-all-function-bodies -experimental-lazy-typecheck -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
protocol a {
  associatedtype b
}
typealias c = ()
extension c: a where b: a {
}
