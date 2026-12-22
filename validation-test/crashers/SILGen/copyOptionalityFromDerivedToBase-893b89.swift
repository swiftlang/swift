// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"copyOptionalityFromDerivedToBase(swift::Lowering::TypeConverter&, swift::ValueDecl*, swift::CanType, swift::CanType)","signatureAssert":"Assertion failed: (derivedTuple->getNumElements() == baseTuple->getNumElements()), function copyOptionalityFromDerivedToBase","signatureNext":"Lowering::TypeConverter::getConstantOverrideInfo"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public class a<each b> {
  public init(c: (repeat each b))
}
public class d: a<> {
}
