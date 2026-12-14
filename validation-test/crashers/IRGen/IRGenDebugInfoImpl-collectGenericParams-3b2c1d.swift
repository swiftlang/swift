// {"extraArgs":["-g"],"kind":"emit-irgen","original":"f991299b","signature":"(anonymous namespace)::IRGenDebugInfoImpl::collectGenericParams(swift::NominalType*, bool)","stackOverflow":true}
// RUN: not --crash %target-swift-frontend -emit-irgen -g %s
class a<b> {
}
protocol c: a<Self> {
}
extension c {
  func d<e: c>(f: e) {
  }
}
