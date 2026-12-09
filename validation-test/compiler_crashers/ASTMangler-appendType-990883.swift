// {"kind":"emit-silgen","signature":"swift::Mangle::ASTMangler::appendType(swift::Type, swift::GenericSignature, swift::ValueDecl const*)","signatureNext":"Mangle::ASTMangler::appendRequirement"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a<b> {
  associatedtype b
  associatedtype c
  var d: () -> c {
    get
  }
}
func e<each f>(
  g: repeat a<each f>
) {
  repeat (each g).d
}
