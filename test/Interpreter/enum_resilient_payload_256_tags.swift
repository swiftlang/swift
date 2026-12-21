// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-build-swift-dylib(%t/%target-library-name(ResilientLib)) -enable-library-evolution %t/Lib.swift -emit-module -emit-module-path %t/ResilientLib.swiftmodule -module-name ResilientLib
// RUN: %target-codesign %t/%target-library-name(ResilientLib)
// RUN: %target-build-swift %t/Main.swift -L %t -I %t -lResilientLib -o %t/main %target-rpath(%t)
// RUN: %target-codesign %t/main
// RUN: %target-run %t/main %t/%target-library-name(ResilientLib) | %FileCheck %s
// REQUIRES: executable_test

// Verify that @frozen enums with resilient empty payloads and 256 tag values
// agree on layout inside and outside their defining library-evolution module.

//--- Lib.swift

public struct EmptyResilient {
  public init() {}
}

@frozen
public enum ResilientSinglePayload256 {
  case p(EmptyResilient)
  case c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15
  case c16, c17, c18, c19, c20, c21, c22, c23, c24, c25, c26, c27, c28, c29, c30, c31
  case c32, c33, c34, c35, c36, c37, c38, c39, c40, c41, c42, c43, c44, c45, c46, c47
  case c48, c49, c50, c51, c52, c53, c54, c55, c56, c57, c58, c59, c60, c61, c62, c63
  case c64, c65, c66, c67, c68, c69, c70, c71, c72, c73, c74, c75, c76, c77, c78, c79
  case c80, c81, c82, c83, c84, c85, c86, c87, c88, c89, c90, c91, c92, c93, c94, c95
  case c96, c97, c98, c99, c100, c101, c102, c103, c104, c105, c106, c107, c108, c109, c110, c111
  case c112, c113, c114, c115, c116, c117, c118, c119, c120, c121, c122, c123, c124, c125, c126, c127
  case c128, c129, c130, c131, c132, c133, c134, c135, c136, c137, c138, c139, c140, c141, c142, c143
  case c144, c145, c146, c147, c148, c149, c150, c151, c152, c153, c154, c155, c156, c157, c158, c159
  case c160, c161, c162, c163, c164, c165, c166, c167, c168, c169, c170, c171, c172, c173, c174, c175
  case c176, c177, c178, c179, c180, c181, c182, c183, c184, c185, c186, c187, c188, c189, c190, c191
  case c192, c193, c194, c195, c196, c197, c198, c199, c200, c201, c202, c203, c204, c205, c206, c207
  case c208, c209, c210, c211, c212, c213, c214, c215, c216, c217, c218, c219, c220, c221, c222, c223
  case c224, c225, c226, c227, c228, c229, c230, c231, c232, c233, c234, c235, c236, c237, c238, c239
  case c240, c241, c242, c243, c244, c245, c246, c247, c248, c249, c250, c251, c252, c253, c254
}

@frozen
public struct ResilientHolder {
  public var e: ResilientSinglePayload256
  public var flag: UInt8

  public init(e: ResilientSinglePayload256, flag: UInt8) {
    self.e = e
    self.flag = flag
  }
}

public func sizeInsideLib() -> Int {
  return MemoryLayout<ResilientSinglePayload256>.size
}

@frozen
public enum ResilientMultiPayload256 {
  case p0(EmptyResilient), p1(EmptyResilient)
  case c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15
  case c16, c17, c18, c19, c20, c21, c22, c23, c24, c25, c26, c27, c28, c29, c30, c31
  case c32, c33, c34, c35, c36, c37, c38, c39, c40, c41, c42, c43, c44, c45, c46, c47
  case c48, c49, c50, c51, c52, c53, c54, c55, c56, c57, c58, c59, c60, c61, c62, c63
  case c64, c65, c66, c67, c68, c69, c70, c71, c72, c73, c74, c75, c76, c77, c78, c79
  case c80, c81, c82, c83, c84, c85, c86, c87, c88, c89, c90, c91, c92, c93, c94, c95
  case c96, c97, c98, c99, c100, c101, c102, c103, c104, c105, c106, c107, c108, c109, c110, c111
  case c112, c113, c114, c115, c116, c117, c118, c119, c120, c121, c122, c123, c124, c125, c126, c127
  case c128, c129, c130, c131, c132, c133, c134, c135, c136, c137, c138, c139, c140, c141, c142, c143
  case c144, c145, c146, c147, c148, c149, c150, c151, c152, c153, c154, c155, c156, c157, c158, c159
  case c160, c161, c162, c163, c164, c165, c166, c167, c168, c169, c170, c171, c172, c173, c174, c175
  case c176, c177, c178, c179, c180, c181, c182, c183, c184, c185, c186, c187, c188, c189, c190, c191
  case c192, c193, c194, c195, c196, c197, c198, c199, c200, c201, c202, c203, c204, c205, c206, c207
  case c208, c209, c210, c211, c212, c213, c214, c215, c216, c217, c218, c219, c220, c221, c222, c223
  case c224, c225, c226, c227, c228, c229, c230, c231, c232, c233, c234, c235, c236, c237, c238, c239
  case c240, c241, c242, c243, c244, c245, c246, c247, c248, c249, c250, c251, c252, c253
}

@frozen
public struct ResilientMultiHolder {
  public var e: ResilientMultiPayload256
  public var flag: UInt8

  public init(e: ResilientMultiPayload256, flag: UInt8) {
    self.e = e
    self.flag = flag
  }
}

public func multiSizeInsideLib() -> Int {
  return MemoryLayout<ResilientMultiPayload256>.size
}

//--- Main.swift

import ResilientLib

@inline(never)
@_optimize(none)
func assignOutside<T>(_ dst: inout T, _ src: T) {
  dst = src
}

// CHECK-LABEL: ResilientSinglePayload256:
// CHECK-NEXT:   size inside library: 2
// CHECK-NEXT:   size outside library: 2
// CHECK-NEXT:   flag after assign outside library: 170
// CHECK-NEXT:   value after assign outside library: c200
var h = ResilientHolder(e: .c0, flag: 0xAA)
assignOutside(&h.e, .c200)
print("ResilientSinglePayload256:")
print("  size inside library: \(sizeInsideLib())")
print("  size outside library: \(MemoryLayout<ResilientSinglePayload256>.size)")
print("  flag after assign outside library: \(h.flag)")
print("  value after assign outside library: \(String(describing: h.e))")

// CHECK-LABEL: ResilientMultiPayload256:
// CHECK-NEXT:   size inside library: 2
// CHECK-NEXT:   size outside library: 2
// CHECK-NEXT:   flag after assign outside library: 170
// CHECK-NEXT:   value after assign outside library: c200
var mh = ResilientMultiHolder(e: .p0(EmptyResilient()), flag: 0xAA)
assignOutside(&mh.e, .c200)
print("ResilientMultiPayload256:")
print("  size inside library: \(multiSizeInsideLib())")
print("  size outside library: \(MemoryLayout<ResilientMultiPayload256>.size)")
print("  flag after assign outside library: \(mh.flag)")
print("  value after assign outside library: \(String(describing: mh.e))")
