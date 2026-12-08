// {"frontendArgs":["-emit-sil","-O","-enable-experimental-com-interop","-module-name","COM"],"kind":"custom","signature":"(anonymous namespace)::DeadFunctionAndGlobalElimination::getMethodInfo(swift::AbstractFunctionDecl*, bool)","signatureAssert":"Assertion failed: (entry->isWitnessMethod == isWitnessMethod), function getMethodInfo","signatureNext":"DeadFunctionAndGlobalElimination::eliminateFunctionsAndGlobals"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -enable-experimental-com-interop -module-name COM %s
public struct IID {
  public init(
    data1: UInt32, data2: UInt16, data3: UInt16,
    data4: (UInt8, UInt8, UInt8, UInt8, UInt8, UInt8, UInt8, UInt8)
  ) {
  }
}
protocol ISwiftObject {
}
@com(interface: "10000000-0000-0000-0000-000000000001")
public protocol P {
  func f()
}
extension P {
  public func g() {
    f()
  }
}
class C: P {
  func f() {
  }
}
