// {aliases:["unknown"],"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck","-experimental-skip-non-exportable-decls"],"kind":"emit-module","signature":"(anonymous namespace)::TypeClassifierBase<(anonymous namespace)::LowerType, swift::Lowering::TypeLowering*>::visit(swift::CanType, swift::Lowering::AbstractionPattern, swift::IsTypeExpansionSensitive_t)","stackOverflow":true}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -enable-library-evolution -experimental-lazy-typecheck -experimental-skip-non-exportable-decls %s
public enum a<b> {
  case x(b)
  case y(a<a>)
}
@inlinable public func f(_ v: a<Int>) {}
