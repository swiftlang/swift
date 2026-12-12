import SafeFFImplInterface

func sumThroughInterface(_ values: Span<CInt>) -> CInt {
  return sumSpan(values.cells())
    + sumRenamedImpl(values.cells())
    + sumLabeled(values: values.cells(), scale: 2)
}

func fillThroughInterface(_ values: consuming MutableSpan<CInt>) {
  fillSpan(values.mutableCells(), 7)
}
