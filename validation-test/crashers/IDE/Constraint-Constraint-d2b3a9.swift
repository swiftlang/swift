// {"kind":"complete","original":"00a750a6","signature":"swift::constraints::Constraint::Constraint(swift::constraints::ConstraintKind, swift::Type, swift::Type, swift::constraints::ConstraintLocator*, llvm::ArrayRef<swift::TypeVariableType*>)","signatureAssert":"Assertion failed: (isAdmissibleType(First)), function Constraint","signatureNext":"Constraint::create"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
class a<b {
  protocol c: a<Self.b> {
    associatedtype b
  }
    d(a )
  {
    d(#^^#
