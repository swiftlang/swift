// RUN: %target-swift-frontend -emit-silgen -enable-sil-opaque-values %s
protocol a {
  associatedtype b: Error
  func c() throws(b)
}
func d<e>(
  f: a
) -> Result<e, Error> {
  do {
    let g = f.c
  }
}
