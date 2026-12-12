// {"extraArgs":["-emit-module-path","/dev/null"],"kind":"emit-sil","original":"1e7b58ab","signature":"swift::ValueDecl::getLocalDiscriminator() const","signatureAssert":"Assertion failed: (LocalDiscriminator != InvalidDiscriminator), function getLocalDiscriminator","signatureNext":"Serializer::DeclSerializer::writeDiscriminatorsIfNeeded"}
// RUN: not --crash %target-swift-frontend -emit-sil -emit-module-path /dev/null %s
class a {
  let b: Int
  init(b: Int) {
    self.b = b
  }
}
class c<e: Hashable> {
  var d: [e]
  var f: [e: a]
  init(d: [e]) {
    self.d = d
    f = [:]
  }
}
class n<e: Hashable>: c<e> {
  var o: Int
  init(d: [e], g: Int) throws {
    o = 0
    super.init(d: d)
  }
  init(d: [e], b: Int) {
    o = 0
    super.init(d: d)
  }
  func h() -> (e) -> a {
    var i = a(b: 2)
    return { p in
      i
    }
  }
}
class m: n<String> {
  var j: [AnyObject]
  override init(d: [String], g: Int) throws {
    j = []
    try super.init(d: d, g: g)
    lazy var k = d.map {
      $0.count
      struct l {
      }
    }
  }
}
