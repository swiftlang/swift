// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -sil-verify-all -verify \
// RUN:   -enable-experimental-feature LifetimeDependence %s

// REQUIRES: swift_feature_LifetimeDependence

func returnOptionalGeneric<T>(_ t: T) -> T? {
  guard .random() else { return nil }
  return t
}

enum Thinger<T> {
  case pair(T, T)
  case single(T)
}

func buildNestedEnum<T>(_ t: T) -> Thinger<T>? {
  if .random() { return .single(t) }
  if .random() { return .pair(t, t) }
  return nil
}

func preconditionGeneric<C: Collection>(_ c: C) {
  precondition(c.count % 4 == 0)
}

// The same value is passed to two owned parameters of one call.
struct FieldName {
  let rawName: String
  let canonicalName: String

  private init(rawName: String, canonicalName: String) {
    self.rawName = rawName
    self.canonicalName = canonicalName
  }

  init?(_ name: String) {
    let s = name + ""
    guard !s.isEmpty else { return nil }
    self.init(rawName: s, canonicalName: s)
  }
}
