// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"typecheck","signature":"swift::NominalType::get(swift::NominalTypeDecl*, swift::Type, llvm::ArrayRef<swift::Type>, swift::ASTContext const&, llvm::ArrayRef<swift::ScopeRef>)","signatureAssert":"Assertion failed: ((!parent || parent->is<NominalType>() || parent->is<UnboundGenericType>()) && \"parent must be a nominal type\"), function get","signatureNext":"TypeChecker::substMemberTypeWithBase"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a = ()
extension a {
  struct b
    func c -> b
