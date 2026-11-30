// {"kind":"typecheck","original":"56a6211e","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  struct b < c {
    struct d < e {
f
      extension {
        struct g < h {
i {
f
