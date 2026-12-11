// {"kind":"emit-silgen","signature":"swift::GenericEnvironment::mapTypeIntoEnvironment(swift::Type) const","signatureAssert":"Assertion failed: (!type->hasPrimaryArchetype() && \"already have a contextual type\"), function mapTypeIntoEnvironment","signatureNext":"TypeBase::isEscapable"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func a<each b, c>(_: () -> (repeat each b), d: (() -> (repeat each b)) -> c) {
}
func e<each b>(f: () -> (repeat each b)) {
  a(f) { g in
  }
}
