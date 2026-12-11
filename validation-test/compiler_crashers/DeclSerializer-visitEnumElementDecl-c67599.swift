// {"extraArgs":["-emit-module-path","/dev/null"],"kind":"emit-sil","original":"c9e38b71","signature":"swift::serialization::Serializer::DeclSerializer::visitEnumElementDecl(swift::EnumElementDecl const*)","signatureAssert":"Assertion failed: (Attr->canAppearOnDecl(D) && \"attribute cannot appear on a \" \"EnumElement\"), function verifyAttrSerializable","signatureNext":"Serializer::DeclSerializer::visit"}
// RUN: not --crash %target-swift-frontend -emit-sil -emit-module-path /dev/null %s
protocol a {
  associatedtype b
  @concurrent static func c(_: b) async -> Self
}
enum d<b>: a {
  case c(b)
}
enum e {
  case f
  case j
}
func h<g>(k: g) -> Int {
  switch k {
  case let i as e:
    switch i {
    case .f:
      return 1
    case .j:
      return 0
    }
  default:
    return 9
  }
}
