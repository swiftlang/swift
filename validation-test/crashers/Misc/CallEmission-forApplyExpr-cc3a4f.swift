// {"frontendArgs":["-emit-silgen","-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"custom","signature":"(anonymous namespace)::CallEmission::forApplyExpr(swift::Lowering::SILGenFunction&, swift::ApplyExpr*)","signatureAssert":"Assertion failed: (Bits.ApplyExpr.ThrowsIsSet), function throws","signatureNext":"Lowering::SILGenFunction::emitApplyExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-library-evolution -experimental-lazy-typecheck %s
let x = Int()
