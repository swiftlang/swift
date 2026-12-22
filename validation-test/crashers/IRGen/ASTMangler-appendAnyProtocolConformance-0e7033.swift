// {"extraArgs":["-g"],"kind":"emit-irgen","signature":"swift::Mangle::ASTMangler::appendAnyProtocolConformance(swift::GenericSignature, swift::CanType, swift::ProtocolConformanceRef)","signatureAssert":"Assertion failed: (genericSig && \"Need a generic signature to resolve conformance\"), function appendAnyProtocolConformance","signatureNext":"Mangle::ASTMangler::appendConcreteProtocolConformance"}
// RUN: not --crash %target-swift-frontend -emit-irgen -g %s
extension Array: Error where Element: Error {
}
struct a<b: Error> {
  let c: b
}
class d {
  let e: String
  init(e: String) {
    self.e = e
  }
  func h<f>(i: a<f>) throws -> Int {
    throw i.c
  }
}
func g<f>(
  j: d
) -> (a<[f]>) throws -> Int {
  let k = d.h as (d) -> (a<[f]>) throws -> Int
  return k(j)
}
