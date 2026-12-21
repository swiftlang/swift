// {"kind":"typecheck","signature":"(anonymous namespace)::TypeResolver::resolveAttributedType(swift::TypeRepr*, swift::TypeResolutionOptions, (anonymous namespace)::TypeAttrSet&)","signatureNext":"TypeResolver::resolveAttributedTypeRepr"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a
  struct Outer<b {
    struct Inner<c {
      func produce->some a
      func d
      ->
      @_opaqueReturnTypeOf("$s4main5OuterV5InnerV7produceQryF", 9  e<Int>
      .
        e<String>
