// {"kind":"typecheck","original":"00936274","signature":"swift::GenericEnvironment::mapTypeIntoEnvironment(swift::GenericEnvironment*, swift::Type)","signatureAssert":"Assertion failed: (!type->hasPrimaryArchetype() && \"already have a contextual type\"), function mapTypeIntoEnvironment","signatureNext":"ActorIsolationChecker::recordCurrentContextIsolation"}
// RUN: not --crash %target-swift-frontend -typecheck %s
enum a<b {
  @globalActor
  actor
    CustomGlobalActor
  {
    static  shared: @CustomGlobalActor()  -> Void = {
      #isolation
