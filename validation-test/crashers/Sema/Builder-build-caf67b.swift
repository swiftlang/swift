// {"extraArgs":["-default-isolation","MainActor"],"kind":"typecheck","original":"614d24bd","signature":"swift::ActorReferenceResult::Builder::build()","signatureAssert":"Assertion failed: (!type->hasTypeParameter() && \"no generic environment provided for type with type parameters\"), function mapTypeIntoEnvironment","signatureNext":"ActorReferenceResult::forReference"}
// RUN: not --crash %target-swift-frontend -typecheck -default-isolation MainActor %s
protocol a {
  associatedtype b
}
class c<i>: a {
  typealias b = i
}
struct d<e: a> {
  var j: e.b
}
struct f<e: c<i>, i> {
  var g: d<e>
}
actor h {
  init() {
    let <#pattern#>: KeyPath<f, Int> = \.g.j
  }
}
