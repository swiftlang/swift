// {"kind":"emit-silgen","original":"0d0a5854","signature":"swift::Lowering::SILGenFunction::emitLoadOfLValue(swift::SILLocation, swift::Lowering::LValue&&, swift::Lowering::SGFContext, bool)","signatureAssert":"Assertion failed: (ty->isLegalSILType() && \"constructing SILType with type that should have been \" \"eliminated by SIL lowering\"), function SILType","signatureNext":"Lowering::SILGenFunction::emitIgnoredExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
protocol a {
  associatedtype b
}
protocol c {
  associatedtype b: d where b.e == Self
  associatedtype f: a where f.b == b
  var g: f {
    get
  }
}
protocol d {
  associatedtype h: a where h.b == Self
  associatedtype e: c where e.b == Self
  var l: h {
    get
  }
}
struct i: a {
  typealias b = j
}
struct k: c {
  var g: i
}
struct j: d {
  typealias e = k
  var l: i {
    _ = _playgroundPrintHook!
  }
}
