// {"extraArgs":["-typo-correction-limit","10"],"kind":"typecheck","signature":"swift::NominalTypeDecl::prepareConformanceTable() const","signatureAssert":"Assertion failed: (!isa<ProtocolDecl>(this) && \"Protocols don't have a conformance table\"), function prepareConformanceTable","signatureNext":"NominalTypeDecl::getAllConformances"}
// RUN: not --crash %target-swift-frontend -typecheck -typo-correction-limit 10 %s
_ = Sequence<Int>.a
