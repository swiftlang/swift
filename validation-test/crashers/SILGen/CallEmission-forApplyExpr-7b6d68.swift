// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"(anonymous namespace)::CallEmission::forApplyExpr(swift::Lowering::SILGenFunction&, swift::ApplyExpr*)","signatureNext":"Lowering::SILGenFunction::emitApplyExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
@_silgen_name("g") public let a = >b
