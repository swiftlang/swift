// {"extraArgs":["-language-mode","6"],"kind":"emit-silgen","original":"5e82842b","signature":"swift::Lowering::ManagedValue::forObjectRValueWithoutOwnership(swift::SILValue)","signatureAssert":"Assertion failed: (value->getOwnershipKind() == OwnershipKind::None), function forObjectRValueWithoutOwnership","signatureNext":"RValueEmitter::visitFunctionConversionExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -language-mode 6 %s
enum a {
  case b(Any)
}
enum c {
  case d(a)
}
func e<f>() -> f {
}
func j<g, h>(
  g: h,
  i: g
) {
}
func m(n: Bool) {
  let k = n
  let o: c = .d(.b(k))
  switch o {
  case .d:
    let l: @convention(thin) () -> Void = e
  }
}
