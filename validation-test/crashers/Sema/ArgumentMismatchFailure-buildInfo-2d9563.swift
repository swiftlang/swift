// {"kind":"typecheck","signature":"swift::constraints::ArgumentMismatchFailure::buildInfo(swift::constraints::Solution const&, swift::constraints::ConstraintLocator*)","signatureNext":"ArgumentMismatchFailure::create"}
// RUN: not --crash %target-swift-frontend -typecheck %s
func a<each b>(_: repeat each b, _: repeat each b)
a(repeat ()
