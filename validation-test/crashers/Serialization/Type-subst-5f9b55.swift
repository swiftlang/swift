// {"extraArgs":["-emit-abi-descriptor-path","/dev/null"],"kind":"emit-module","signature":"swift::Type::subst(swift::InFlightSubstitution&) const","signatureAssert":"Assertion failed: (!getPointer()->getAs<GenericFunctionType>() && \"Perhaps you want GenericFunctionType::substGenericArgs() instead\"), function subst","signatureNext":"SwiftDeclCollector::constructTypeNode"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -emit-abi-descriptor-path /dev/null %s
public protocol b {
  associatedtype c
  func d() -> c
}
public struct e: b {
  public func d() -> some Any {
    0
  }
}
public enum f<g> {
  case x(e.c)
}
