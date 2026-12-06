// {"kind":"typecheck","original":"2e27326c","signature":"swift::TypeTransform<swift::Type::transformRec(llvm::function_ref<std::__1::optional<swift::Type> (swift::TypeBase*)>) const::Transform>::doIt(swift::Type, swift::TypePosition)","stackOverflow":true}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// This test crashes by overflowing the stack, set a suitable timeout to ensure it doesn't take too long.
// RUN: not %{python} %swift_src_root/test/Inputs/timeout.py 10 \
// RUN:             %target-swift-frontend -typecheck %s || \
// RUN: not --crash %target-swift-frontend -typecheck %s

// Since the test is slow, only run it for a single OS.
// REQUIRES: OS=macosx

@resultBuilder enum a {
  static  buildPartialBlock< b >(first : b) ->[b]static func buildPartialBlock(
    accumulated: , next b @a
  func c -> some Collection {
    c
