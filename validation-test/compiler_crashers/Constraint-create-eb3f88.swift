// {"kind":"typecheck","signature":"swift::constraints::Constraint::create(swift::constraints::ConstraintSystem&, swift::constraints::ConstraintKind, swift::Type, swift::Type, swift::constraints::ConstraintLocator*, llvm::ArrayRef<swift::TypeVariableType*>)","signatureAssert":"Assertion failed: ((kind != ConstraintKind::ConformsTo && kind != ConstraintKind::NonisolatedConformsTo && kind != ConstraintKind::TransitivelyConformsTo) || second->isAnyExistentialType()), function create","signatureNext":"ConstraintSystem::addConstraint"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a < each b {
  c<d, each e, each g>(d) where d == a<repeat Array<each e>>,
  d == a<repeat Array<Optional<each g>>>
  func f(h
    : a < Int >>) {
    c(h
