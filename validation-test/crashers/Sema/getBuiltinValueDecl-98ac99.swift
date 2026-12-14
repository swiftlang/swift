// {"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"typecheck","original":"52cd546d","signature":"swift::getBuiltinValueDecl(swift::ASTContext&, swift::Identifier)","signatureNext":"BuiltinUnit::LookupCache::lookupValue"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
Builtin.bitcast_Word_Int640
