// {"extraArgs":["-O","-module-name","main","-parse-as-library"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitTryApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -module-name main -parse-as-library %s
protocol a: Error {
}
class b: a {
  let c: Int
  init(c: Int) {
    self.c = c
  }
}
class d: b {
}
class e {
  let f: Int
  init(f: Int) {
    self.f = f
  }
}
class g: e {
  let h: String
  init(f: Int, h: String) {
    self.h = h
    super.init(f: f)
  }
  convenience init(h: String) {
    self.init(h: h)
  }
  static func i() -> g {
    i()
  }
}
func m(flag: Bool) throws(d) -> g {
  .i()
}
@inline(never)
func j(_ body: (Bool) throws(b) -> e) -> Int {
  do {
    let k = try body(true)
    return k.f
  } catch {
    return error.c
  }
}
@main
struct l {
  static func main() {
    j(m)
  }
}
