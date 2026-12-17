// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::TypeBase::getReferenceCounting()","signatureNext":"UnownedStorageType::isLoadable"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public protocol a: AnyObject {
}
open class b {
  public init() {
  }
}
public struct c<h: AnyObject> {
  unowned public var d: h
}
@inlinable public func e<f: a>(_: f) {
  class i: b {
    var g: c<f>
  }
}
