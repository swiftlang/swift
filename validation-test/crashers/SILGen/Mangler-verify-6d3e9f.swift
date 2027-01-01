// {"kind":"emit-silgen","original":"3e7b1159","signature":"swift::Mangle::Mangler::verify(llvm::StringRef, swift::Mangle::ManglingFlavor)","signatureNext":"Mangle::ASTMangler::mangleClosureEntity"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
@available(SwiftStdlib 6.2, *)
enum a<let b: Int, c> {
  case d([c])
}
class e {
  init(f: Int) {
  }
}
@available(SwiftStdlib 6.2, *)
struct g<let p: Int> {
  var h: e
  var i: a<p, e>
}
@available(SwiftStdlib 6.2, *)
func n<j, k>(
  q: j,
  l: k
) {
  let r = e(f: 2)
  g<4>(
    h: r,
    i: .d([]
    )
  )
  if let o = 0 {
    var m = a<9_223_372_036_854_775_807, e>.d
  }
}
