// {"extraArgs":["-O"],"kind":"emit-irgen","signature":"swift::irgen::LocalTypeDataCache::tryGet(swift::irgen::IRGenFunction&, swift::irgen::LocalTypeDataKey, bool, swift::irgen::DynamicMetadataRequest)","signatureNext":"IRGenFunction::tryGetLocalTypeMetadata"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -O %s
func a<b>(_: b.Type) {
}
struct c<b> {
}
typealias d<b> = c<c<b>>
typealias e<b> = d<d<b>>
typealias k<b> = e<e<b>>
typealias g<b> = k<k<b>>
typealias h<b> = g<g<b>>
@available(SwiftStdlib 5.9, *)
public class i<each b> {
  public func f<j>(_: j) {
    a(h<k<d<c<j>>>>.self)
    a((repeat each b).self)
  }
}
