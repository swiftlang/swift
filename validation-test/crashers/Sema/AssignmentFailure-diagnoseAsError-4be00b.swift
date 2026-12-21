// {"kind":"typecheck","signature":"swift::constraints::AssignmentFailure::diagnoseAsError()","signatureAssert":"Assertion failed: (!isSpecial() && \"Cannot retrieve identifier from special names\"), function getIdentifier","signatureNext":"MutatingMemberRefOnImmutableBase::diagnoseAsError"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a {
  init() mutating func callAsFunction
  var b = a.init {
