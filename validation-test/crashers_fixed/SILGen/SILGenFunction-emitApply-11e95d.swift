// RUN: %target-swift-frontend -emit-silgen -enable-sil-opaque-values %s
protocol a: Error {
  func b<c>(_: c) -> (Self, c)
}
func d<e, f>(_: e, body: (e) -> f) {
}
func g<e>(h: a, i: e) {
  d(h) { j in
    j.b(i)
  }
}
