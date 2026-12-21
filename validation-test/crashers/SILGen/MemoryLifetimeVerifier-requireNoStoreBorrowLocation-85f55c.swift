// {"kind":"emit-silgen","original":"903c495d","signature":"(anonymous namespace)::MemoryLifetimeVerifier::requireNoStoreBorrowLocation(swift::SILValue, swift::SILInstruction*)","signatureNext":"MemoryLifetimeVerifier::checkFuncArgument"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
func a<b>(_: sending b) {
}
func c<each d, each e, each i>(f: repeat each d, g: repeat each i)
where
  repeat each d
    == each e
{
  for h in repeat each f {
    let j: nonisolated(nonsending) () async -> Void = {
      a(
        #isolation)
    }
  }
}
