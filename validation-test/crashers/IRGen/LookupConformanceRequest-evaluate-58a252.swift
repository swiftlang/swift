// {"extraArgs":["-gdwarf-types"],"kind":"emit-irgen","original":"169f4346","signature":"swift::LookupConformanceRequest::evaluate(swift::Evaluator&, swift::LookupConformanceDescriptor) const","signatureAssert":"Assertion failed: (!(type->is<SILFunctionType, SILBoxType, SILMoveOnlyWrappedType, SILPackType, SILTokenType>())), function evaluate","signatureNext":"LookupConformanceRequest::OutputType"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -gdwarf-types %s
@available(SwiftStdlib 5.9, *)
struct a<each b> {
  func c() -> (repeat each b) {
    fatalError()
  }
  func d<each e>(g: Int32, f: repeat each e) -> Int32 {
    let h = a<String, repeat each e>.c
    return g
  }
}
