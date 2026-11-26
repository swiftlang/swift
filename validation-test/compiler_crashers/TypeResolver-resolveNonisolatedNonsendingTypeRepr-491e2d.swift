// {"kind":"typecheck","signature":"(anonymous namespace)::TypeResolver::resolveNonisolatedNonsendingTypeRepr(swift::NonisolatedNonsendingTypeRepr*, swift::TypeResolutionOptions)","signatureNext":"TypeResolver::resolveType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
func a()
: nonisolated(nonsending)(nonisolated(nonsending)() async->Void
