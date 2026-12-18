import Methods
import SafeFFImplMethodsInterface

func sumThroughInterface(_ stats: Stats, _ values: Span<CInt>) -> CInt {
  return unsafe stats.sumMethod(values.cells())
}

func fillThroughInterface(
  _ stats: inout Stats, _ values: consuming MutableSpan<CInt>
) {
  unsafe stats.fillMethod(values.mutableCells())
}
