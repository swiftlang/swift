// {"kind":"typecheck","extraArgs":["-enable-upcoming-feature","InferIsolatedConformances"],"signature":"swift::inferConformanceIsolation(swift::NormalProtocolConformance*, bool)","signatureAssert":"Assertion failed: (!isa<ProtocolDecl>(this) && \"For inherited protocols, use ProtocolDecl::inheritsFrom() or \" \"ProtocolDecl::getInheritedProtocols()\"), function getAllProtocols","signatureNext":"ConformanceIsolationRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-upcoming-feature InferIsolatedConformances %s
// REQUIRES: swift_feature_InferIsolatedConformances
@reparentable
protocol P {
}
protocol Q: P {
}
extension Q: @reparented P {
}
