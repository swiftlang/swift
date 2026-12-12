import Functions
import SafeFFImplExecutionMain

// A safe implementation is visible to other modules under its Swift name.

// int sumFromClient(int count);
@cxx @implementation
public func sumFromClient(_ count: CInt) -> CInt {
  let values = Array(1...count)
  return sumRenamedImpl(values.span.cells())
    + sumLabeled(values: values.span.cells(), scale: 10)
}
