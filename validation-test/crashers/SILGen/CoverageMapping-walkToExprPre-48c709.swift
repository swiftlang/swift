// {"extraArgs":["-profile-generate","-profile-coverage-mapping"],"kind":"emit-silgen","original":"77bddb4b","signature":"(anonymous namespace)::CoverageMapping::walkToExprPre(swift::Expr*)","signatureAssert":"Assertion failed: (!RegionStack.empty() && \"Must be within a region\"), function walkToExprPre","signatureNext":"Traversal::doIt"}
// RUN: not --crash %target-swift-frontend -emit-silgen -profile-generate -profile-coverage-mapping %s
@section("__DATA__mysection") let a = 0
