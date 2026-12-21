// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"emit-silgen","signature":"(anonymous namespace)::ExpanderBase<(anonymous namespace)::TranslateArguments, (anonymous namespace)::ParamInfo>::expand(swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"TranslateArguments::expandParam"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
public protocol a {
  static prefix func - (b: Self) -> Self
}
extension Int: a {
}
typealias c<each d> = (repeat each d)
extension c: a where repeat each d: a {
  public static prefix func - (b: Self) -> Self {
  }
}
