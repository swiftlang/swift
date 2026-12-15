// {"kind":"emit-silgen","signature":"(anonymous namespace)::TranslateArguments::expandSingleOuterInnerTuple(swift::Lowering::AbstractionPattern, swift::CanTypeWrapper<swift::TupleType>, swift::Lowering::AbstractionPattern, swift::CanTypeWrapper<swift::TupleType>, swift::Lowering::ManagedValue)","signatureAssert":"Assertion failed: (innerOrigType.isTuple()), function expandSingleOuterInnerTuple","signatureNext":"TranslateArguments::expandSingleOuter"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class d {
  init(e: Int) {
  }
}
class f: d {
}
class g: f {
}
func h<each i, each k>(_: (repeat each i) -> (repeat each k), _: repeat each i) {
}
func j(a: g, b: ()?, c: ()) {
  h(j, g(e: 1), nil, ())
}
