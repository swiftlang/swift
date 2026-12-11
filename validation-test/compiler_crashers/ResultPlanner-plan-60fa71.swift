// {"kind":"emit-silgen","original":"2fa3b070","signature":"(anonymous namespace)::ResultPlanner::plan(swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType, swift::CanTypeWrapper<swift::SILFunctionType>, swift::CanTypeWrapper<swift::SILFunctionType>)","signatureAssert":"Assertion failed: (AllInnerResults.empty()), function plan","signatureNext":"Lowering::SILGenFunction::emitProtocolWitness"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
  associatedtype b
  var c: b {
    borrow
  }
}
struct d: a {
  var c: ()
}
