// {"kind":"typecheck","signature":"swift::TypeTransform<swift::Type::transformRec(llvm::function_ref<std::__1::optional<swift::Type> (swift::TypeBase*)>) const::Transform>::doIt(swift::Type, swift::TypePosition)","signatureAssert":"Assertion failed: (found != typeVars.end()), function operator()","signatureNext":"TypeTransform::transformPackElementType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
enum a typealias b<each c, d, e> = (repeat(each c d)) struct f < each c {
typealias g<each d, e> =
(repeat b<repeat each c, each d, e>)func h<each c, each d>(
f<repeat each c>.g<repeat each d, a>)
i<each j>(k
: f<Int>.g<repeat each j, a>) {h(k
