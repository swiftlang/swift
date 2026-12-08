// {"kind":"emit-silgen","signature":"swift::Mangle::ASTMangler::mangleReabstractionThunkHelper(swift::CanTypeWrapper<swift::SILFunctionType>, swift::Type, swift::Type, swift::Type, swift::Type, swift::ModuleDecl*)","signatureNext":"Lowering::SILGenModule::getOrCreateReabstractionThunk"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
  associatedtype b where b == Self?
}
@available(SwiftStdlib 6.0, *)
struct c<each d> {
  func e() -> () -> (repeat each d) {
  }
}
@available(SwiftStdlib 6.0, *)
func f<each h: a>(i: repeat each h) {
  let g = c<repeat ((each h).b) -> Bool>.e
}
