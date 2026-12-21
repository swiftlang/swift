// RUN: %target-swift-frontend -emit-silgen -enable-sil-opaque-values %s
protocol a: Error {
}
func b<c: a>(_: c) -> c {
}
func d<e>(f: a) -> e {
  let g = b(f)
}
