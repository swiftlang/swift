import References
import SafeFFImplReferencesInterface

func readThroughInterface(
  _ values: Span<CInt>, _ tracked: borrowing Tracked
) -> CInt {
  var counter: CInt = 0
  unsafe countInto(values.cells(), &counter)
  let pair = Pair(first: 1, second: 2)
  return unsafe counter + sumWith(values.cells(), pair)
    + sumTracked(values.cells(), tracked)
}

func fillThroughInterface(_ values: consuming MutableSpan<CInt>) {
  let seven: CInt = 7
  unsafe fillFrom(values.mutableCells(), seven)
}
