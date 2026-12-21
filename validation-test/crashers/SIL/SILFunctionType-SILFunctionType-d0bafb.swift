// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::SILFunctionType::SILFunctionType(swift::GenericSignature, swift::SILExtInfo, swift::SILCoroutineKind, swift::ParameterConvention, llvm::ArrayRef<swift::SILParameterInfo>, llvm::ArrayRef<swift::SILYieldInfo>, llvm::ArrayRef<swift::SILResultInfo>, std::__1::optional<swift::SILResultInfo>, swift::SubstitutionMap, swift::SubstitutionMap, swift::ASTContext const&, swift::RecursiveTypeProperties, swift::ProtocolConformanceRef)","signatureAssert":"Assertion failed: (genericSig->isEffectivelyGeneric() && \"If all generic parameters are concrete, SILFunctionType should \" \"not have a generic signature at all\"), function SILFunctionType","signatureNext":"SILFunctionType::get"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
public protocol a<b>: AnyObject {
  associatedtype b: c where b.d == Self
}
public protocol c<d> {
  associatedtype d: a where d.b == Self
  associatedtype e
}
class f<g, h> {
}
class i<j> {
}
class k<j, l> {
  static func m(_ y: f<i<j>, l>) -> k {
    y as! k
  }
}
class n<o> {
}
struct p<o> {
  func r(_ s: o, z: Int) -> o {
    r(s, z: 1)
  }
}
func q<b: c>(
  aa: f<i<b.e>, a<b>>,
  ab: n<c<b.d>>
) -> (k<b.e, a<b>>, n<c<b.d>>) {
  (.m(aa), ab)
}
func u<b>(
  _ ac: a<b>,
  _ ab: n<a<b>>
) -> (a, n<a<b>>) {
  let ad = p<a<b>>()
  let ae = ad.r(ac, z: 3)
  let af = ab
  return (ae, af)
}
public class v: c {
  public typealias d = t
  public typealias e = Int
}
public class t: a {
  public typealias b = v
}
class w: n<a<v>> {
}
public func x() {
  let ac = t()
  u(ac, w())
}
