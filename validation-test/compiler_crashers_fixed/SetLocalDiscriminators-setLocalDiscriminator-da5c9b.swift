// {"kind":"typecheck","original":"040dcd24","signature":"(anonymous namespace)::SetLocalDiscriminators::setLocalDiscriminator(swift::ValueDecl*)","signatureAssert":"Assertion failed: (LocalDiscriminator == InvalidDiscriminator && \"LocalDiscriminator is set multiple times\"), function setLocalDiscriminator","signatureNext":"SetLocalDiscriminators::walkToExprPre"}
// RUN: not %target-swift-frontend -typecheck %s
protocol a
  let b  0 {
    {
      $c in
      let d: some a
