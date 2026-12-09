// {"kind":"complete","original":"ec1d91c5","signature":"swift::constraints::ConstraintSystem::performMemberLookup(swift::constraints::ConstraintKind, swift::DeclNameRef, swift::Type, swift::FunctionRefInfo, swift::constraints::ConstraintLocator*, bool)::$_0::operator()(swift::constraints::OverloadChoice) const","signatureAssert":"Assertion failed: (Ptr && \"Cannot dereference a null GenericSignature!\"), function operator->","signatureNext":"ConstraintSystem::simplifyMemberConstraint"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a
  extension a {
    struct b {
        c<each d: a>(repeat each d)
      {
        c(.b
        #^^#
