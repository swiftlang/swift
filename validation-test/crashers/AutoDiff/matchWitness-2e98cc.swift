// {"kind":"typecheck","original":"1e48f7c1","signature":"swift::matchWitness(swift::DeclContext*, swift::ValueDecl*, swift::ValueDecl*, llvm::function_ref<swift::MatchWitnessTypes ()>, llvm::function_ref<std::__1::optional<swift::RequirementMatch> (swift::Type, swift::Type)>, llvm::function_ref<std::__1::optional<swift::RequirementMatch> (swift::LifetimeDependentInterface const&, swift::LifetimeDependentInterface const&)>, llvm::function_ref<swift::RequirementMatch (bool, llvm::ArrayRef<swift::OptionalAdjustment>)>)","signatureAssert":"Assertion failed: (capacity == other->capacity), function isSupersetOf","signatureNext":"WitnessChecker::findBestWitness"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
protocol a: Differentiable {
  @differentiable  func +(    _: Self, _: Self)
  ->Self
}
struct b: a
  @differentiable func + (_: b , _: b ) -> b
