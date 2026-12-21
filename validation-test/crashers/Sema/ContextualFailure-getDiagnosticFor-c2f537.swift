// {"kind":"typecheck","signature":"swift::constraints::ContextualFailure::getDiagnosticFor(swift::ContextualTypePurpose, swift::Type)","signatureAssert":"Assertion failed: (Ptr && \"Cannot dereference a null Type!\"), function operator->","signatureNext":"InOutConversionFailure::diagnoseAsError"}
// RUN: not --crash %target-swift-frontend -typecheck %s
{ struct a func b< c >->c->() var _: (inout a)->() = b()
