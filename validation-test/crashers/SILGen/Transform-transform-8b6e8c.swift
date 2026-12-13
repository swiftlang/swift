// {"kind":"emit-silgen","signature":"(anonymous namespace)::Transform::transform(swift::Lowering::ManagedValue, swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType, swift::SILType, swift::Lowering::SGFContext)","signatureNext":"TranslateArguments::processSingleInto"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
  associatedtype b
  associatedtype c
  associatedtype d: Error
  func e(f: b) async throws(d) -> c
}
class g<h, i, j: Error> {
  func e(f: h) async throws(j) -> i {
  }
}
class k<l, m, j: Error>: g<(l, l), (m, m), j> {
}
class n<o, j: Error>: k<o, [o], j> {
  override func e(f: (o, o)) async throws(j) -> ([o], [o]) {
  }
}
extension n: a {
}
