// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -sil-verify-all -verify %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -disable-sil-opaque-values -sil-verify-all -verify %s -o /dev/null

// A lexical binding of an enum payload consumed directly into an existential.

public protocol P {}

public func use(_ p: P) {}

extension P {
  var alt: Self? { nil }

  public func f(_ b: Bool) {
    let x: P
    if b {
      guard let y = self.alt else { return }
      x = y
    } else {
      x = self
    }
    use(x)
  }
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-lifetime-resolution -sil-verify-all -verify %s -o /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-lifetime-resolution -disable-sil-opaque-values -sil-verify-all -verify %s -o /dev/null
