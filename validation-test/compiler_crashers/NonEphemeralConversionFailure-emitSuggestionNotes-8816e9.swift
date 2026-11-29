// {"kind":"typecheck","signature":"swift::constraints::NonEphemeralConversionFailure::emitSuggestionNotes() const::$_1::operator()() const","signatureAssert":"Assertion failed: (pointeeType && \"Expected a pointer!\"), function operator()","signatureNext":"NonEphemeralConversionFailure::diagnoseAsError"}
// RUN: not --crash %target-swift-frontend -typecheck %s
func a(@_nonEphemeral  UnsafePointer<Int>??) {
  var b = 1
  a(&b
