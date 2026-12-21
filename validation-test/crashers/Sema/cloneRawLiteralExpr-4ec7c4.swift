// {"kind":"typecheck","original":"2f906db1","signature":"cloneRawLiteralExpr(swift::ASTContext&, swift::LiteralExpr*)","signatureAssert":"Assertion failed: (detail::isPresent(Val) && \"dyn_cast on a non-existent value\"), function dyn_cast","signatureNext":"deriveBodyRawRepresentable_raw"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a {
  enum b: Character {
    case x
  }
  var c = b.rawValue
}
