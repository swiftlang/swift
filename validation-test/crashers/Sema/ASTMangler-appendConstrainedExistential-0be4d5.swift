// {"kind":"typecheck","signature":"swift::Mangle::ASTMangler::appendConstrainedExistential(swift::Type, swift::GenericSignature, swift::ValueDecl const*)","stackOverflow":true}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a<b> {
  associatedtype b
}
struct c: a {
  typealias b = c
}
func d() -> a<some a> {
  c()
}
