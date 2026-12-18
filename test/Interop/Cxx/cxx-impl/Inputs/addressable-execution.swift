import Addressable

extension Widget {
  @unsafe @cxx @implementation
  public func passesSelf() -> Bool { isCurrent(self) }

  @unsafe @cxx @implementation
  public func callsMember() -> Bool { isThisCurrent() }

  @unsafe @cxx @implementation
  public func passesParam(_ w: borrowing Widget) -> Bool { isCurrent(w) }

  // The `@Sendable` that the header's `f` lacks is tolerated.
  @unsafe @cxx @implementation
  public func passesParamSendable(
    _ w: borrowing Widget, _ f: (@convention(c) @Sendable () -> Void)?
  ) -> Bool { isCurrent(w) }

  @unsafe @cxx @implementation
  public func valuePtr() -> UnsafePointer<CInt>? { addressOf(value) }

  @unsafe @cxx @implementation
  public func readAcross() -> CInt {
    let before = value
    reenter()
    return before * 1000 + value
  }

  @unsafe @cxx @implementation
  public func readParamAcross(_ w: borrowing Widget) -> CInt {
    let before = w.value
    reenter()
    return before * 1000 + w.value
  }
}
