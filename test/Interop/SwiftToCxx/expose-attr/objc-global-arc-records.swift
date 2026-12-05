import Foundation

// @_expose(Cxx) globals over Clang-imported ARC records. The C++ caller
// (see objc-global-arc-records-execution.cpp) calls each of these; the
// printed values prove the conventions match on both sides.

// Loadable record: direct conventions both ways.
@_expose(Cxx) public func exposedVend() -> ARCPointInfo {
  return ARCPointInfo(object: nil, x: 1, y: 2)
}
@_expose(Cxx) public func exposedRead(_ p: ARCPointInfo) -> Double {
  return p.x + p.y
}

// Address-only record: sret return, indirect parameter.
@_expose(Cxx) public func exposedVendBox() -> PolyARCBox {
  return makePoly()
}
@_expose(Cxx) public func exposedReadBox(_ b: PolyARCBox) -> Int32 {
  return b.tag
}

// @objc globals (SE-0495) over the same records. These get C entry points;
// the C++ caller references them as extern "C".
@objc public func objcVend() -> ARCPointInfo {
  return ARCPointInfo(object: nil, x: 3, y: 4)
}
@objc public func objcRead(_ p: ARCPointInfo) -> Double {
  return p.x * 10 + p.y
}
@objc public func objcVendBox() -> PolyARCBox {
  return makePoly()
}
@objc public func objcReadBox(_ b: PolyARCBox) -> Int32 {
  return b.tag * 2
}
