// RUN: %target-swift-frontend -emit-sil %s

@_transparent func f(a: Any.Type) -> Any {
  return a
}

func g(a: Any.Type) {
  f(a: a)
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil %s
