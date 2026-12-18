// {"kind":"typecheck","signature":"(anonymous namespace)::TypeResolver::resolveAttributedType(swift::TypeRepr*, swift::TypeResolutionOptions, (anonymous namespace)::TypeAttrSet&)","signatureNext":"TypeResolver::resolveAttributedTypeRepr"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a
  struct Outer<b {
    struct Inner<c {
      produce->some a
      func d
      :
      @_opaqueReturnTypeOf("$s4main5OuterV5InnerV7produceQryF", 9  e<Int>
      .
        e<String>
