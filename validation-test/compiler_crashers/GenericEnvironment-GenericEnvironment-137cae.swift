// {"kind":"typecheck","signature":"swift::GenericEnvironment::GenericEnvironment(swift::GenericSignature, unsigned long long, swift::CanTypeWrapper<swift::GenericTypeParamType>, swift::SubstitutionMap)","signatureAssert":"Assertion failed: (i == openedPacksBuffer.size()), function GenericEnvironment","signatureNext":"GenericEnvironment::forOpenedElement"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
}
protocol c: a
  protocol d: c where b == Int
    func e<each f, each i>(g: repeat each i)
    where
      repeat each f: c,
      repeat (each f).b == (each i).b, repeat each f == (each i).h,
      repeat each i: d
    {
      repeat (g
