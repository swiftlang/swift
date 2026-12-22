// {"kind":"emit-silgen","original":"ce5353f8","signature":"(anonymous namespace)::Transform::transform(swift::Lowering::ManagedValue, swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType, swift::SILType, swift::Lowering::SGFContext)","signatureNext":"TranslateArguments::processIntoGuaranteed"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
class a {
  func b<c>(g: (Self) throws(c) -> Void) -> Self {
  }
}
class d: a {
  func e() -> Self {
    b { f in
    }
  }
}
