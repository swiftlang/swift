// {"extraArgs":["-O","-g","-enable-experimental-feature","TupleConformances"],"kind":"emit-irgen","original":"4735a833","signature":"swift::Mangle::Mangler::verify(llvm::StringRef, swift::Mangle::ManglingFlavor)","signatureNext":"Mangle::ASTMangler::mangleTypeForDebugger"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -O -g -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
protocol a {
  associatedtype b
  func c(_: () async throws -> b) async throws -> b
}
typealias d<each e> = (repeat each e)
extension d: a where repeat each e: a {
  typealias b = (repeat (each e).b)
  func c(_ f: () async throws -> b) async throws -> b {
    try await f()
  }
}
@inline(never)
func k<g: a>(
  _ h: g,
  l: () -> g.b
) async throws -> g.b {
  try await h.c(l)
}
public func i() async throws {
  let j = try await k(()) {
  }
}
