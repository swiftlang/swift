// {"kind":"typecheck","original":"4a332ff6","signature":"swift::constraints::ArgumentMismatchFailure::diagnoseKeyPathAsFunctionResultMismatch() const","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"ArgumentMismatchFailure::diagnoseAsError"}
// RUN: not --crash %target-swift-frontend -typecheck %s
func a<each b>(_: repeat each b) where repeat each b: AnyKeyPath
a(\c,
d
, .e
