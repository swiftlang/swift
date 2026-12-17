// {"kind":"emit-silgen","original":"c4a1d59b","signature":"swift::Lowering::SILGenFunction::emitEnumConstructor(swift::EnumElementDecl*)","signatureAssert":"Assertion failed: (!type->hasTypeParameter()), function mapTypeIntoEnvironment","signatureNext":"Lowering::SILGenModule::emitFunctionDefinition"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
struct a<b> {
}
protocol c {
  associatedtype d
  static func e(_: d) -> Self
}
protocol f {
  associatedtype l where l == Int?
  associatedtype g: c where g.d == a<l>
  static func h(_: g) -> Self
}
enum i: c {
  case e(a<Int?>)
}
struct j<b> {
}
extension j<a<i>> {
  enum k: f {
    case h(i)
  }
}
