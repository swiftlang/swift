// {"extraArgs":["-enable-library-evolution"],"kind":"emit-silgen","original":"8c64378b","signature":"(anonymous namespace)::DefaultWriter::printRecArbitrary(std::__1::function<void ((anonymous namespace)::Label)>, (anonymous namespace)::Label)","stackOverflow":true}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-library-evolution %s
public class a<b> {
  public init() {
  }
}
public protocol c: a<Self> {
  init()
}
