// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::Mangle::ASTMangler::mangleDefaultArgumentEntity(swift::DeclContext const*, unsigned int, swift::Mangle::ASTMangler::SymbolKind)","signatureNext":"SILDeclRef::mangle"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public protocol a {
  associatedtype North: a
  associatedtype c
  associatedtype d: a where d == North.c, d == c.North
}
public struct e<f: a> {
  public func g(h: Int = 0) -> e<f.c> {
  }
}
