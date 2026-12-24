import CellSelf
import SafeFFImplCellSelfInterface

func sumThroughInterface(
  _ counter: Ref<Cell<Counter>>, _ values: Span<CInt>
) -> CInt {
  return counter.sum(values.cells()) +
    counter.scale(values: values.cells(), by: 2)
}

func fillThroughInterface(
  _ counter: Ref<MutableCell<Counter>>, _ values: consuming MutableSpan<CInt>
) {
  counter.fill(values.mutableCells())
}
