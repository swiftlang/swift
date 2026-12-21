// {"kind":"typecheck","original":"b96aeed6","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (Result->isCanonical()), function computeCanonicalType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a where b == Self
  extension {
    func c<each d>(_: repeat (each d)) where repeat each d : a
