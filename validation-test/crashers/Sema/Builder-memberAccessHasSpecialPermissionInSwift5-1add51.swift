// {"kind":"typecheck","original":"0736c17c","signature":"swift::ActorReferenceResult::Builder::memberAccessHasSpecialPermissionInSwift5(swift::DeclContext const*, swift::ReferencedActor&, swift::ValueDecl const*, swift::SourceLoc, std::__1::optional<swift::VarRefUseEnv>)","signatureNext":"ActorReferenceResult::Builder::checkedByFlowIsolation"}
// RUN: not --crash %target-swift-frontend -typecheck %s
actor a {
func b()
  nonisolated(nonsending) init() async {
    b
