import Virtual
import SafeFFImplVirtualInterface

func areaThroughInterface(_ shape: Shape, _ p: UnsafePointer<CInt>) -> CInt {
  return shape.area(p, 1)
}

func plainThroughInterface(_ shape: Shape, _ values: Span<CInt>) -> CInt {
  return shape.plain(values.cells())
}
