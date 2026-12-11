// {"frontendArgs":["-typecheck","-cxx-interoperability-mode=default","-Xcc","-std=c++23"],"kind":"custom","signature":"swift::ClangImporter::Implementation::getAvailabilityFloor(swift::Decl*)","signatureAssert":"Assertion failed: ((!clangDecl || getNeededCArrayCounterpart(clangDecl) == CArrayProjection::Modern || decl->getAttrs().hasAttribute<CArrayProjectionAttr>()) && \"getAvailabilityFloor() before registerCArrayProjections()\"), function getAvailabilityFloor","signatureNext":"ClangImporter::Implementation::importAttributes"}
// RUN: not --crash %target-swift-frontend -typecheck -I %S/Inputs/Implementation-getAvailabilityFloor-6d16ba -cxx-interoperability-mode=default -Xcc -std=c++23 %s
// REQUIRES: OS=macosx
import CxxMod
S.ptr
