// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-irgen","signature":"(anonymous namespace)::ImportResolver::bindPendingImports()","signatureAssert":"Assertion failed: (!M->getFiles().empty() && isa<ClangModuleUnit>(M->getFiles().front())), function getTopLevelModule","signatureNext":"performImportResolution"}
// RUN: not --crash %target-swift-frontend -emit-irgen -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin.a
