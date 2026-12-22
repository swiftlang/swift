// {"extraArgs":["-experimental-skip-all-function-bodies","-experimental-lazy-typecheck","-emit-module-interface-path","/dev/null","-swift-version","5"],"kind":"emit-sil","signature":"swift::getInterfaceVisibility(swift::Decl const*)","signatureAssert":"Assertion failed: (detail::isPresent(Val) && \"dyn_cast on a non-existent value\"), function dyn_cast","signatureNext":"InheritedProtocolCollector::collectProtocols"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -experimental-skip-all-function-bodies -experimental-lazy-typecheck -emit-module-interface-path /dev/null -swift-version 5 %s
public enum E: Int {
  case x
}
extension E.RawValue {
}
