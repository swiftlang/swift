import SafeFFImplInterface

func sumThroughInterface(_ values: Span<CInt>) -> CInt {
  return sumSpan(values.cells())
    + sumRenamedImpl(values.cells())
    + sumLabeled(values: values.cells(), scale: 2)
}

func fillThroughInterface(_ values: consuming MutableSpan<CInt>) {
  fillSpan(values.mutableCells(), 7)
}

func restrictThroughInterface(_ values: inout MutableSpan<CInt>) {
  fillRestrict(&values, 7)
}

func bufferThroughInterface(_ values: UnsafeBufferPointer<CInt>) -> CInt {
  return unsafe sumBuffer(values)
}
