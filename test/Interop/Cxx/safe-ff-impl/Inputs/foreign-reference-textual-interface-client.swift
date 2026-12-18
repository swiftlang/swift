import ForeignReference
import SafeFFImplForeignReferenceInterface

func sumThroughInterface(_ counter: Counter, _ values: Span<CInt>) -> CInt {
  return counter.sum(values.cells())
}

func retainedThroughInterface(
  _ counter: Counter, _ values: Span<CInt>
) -> Counter {
  return counter.retained(values.cells())
}

func inheritedThroughInterface(
  _ derived: Derived, _ values: Span<CInt>
) -> CInt {
  return derived.inherited(values.cells())
}
