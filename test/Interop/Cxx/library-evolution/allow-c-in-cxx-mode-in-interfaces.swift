// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Build a Swift library that uses symbols from a C library without enabling C++ interop.
// RUN: %target-build-swift %t/uses-c-library.swift -emit-module -emit-library -enable-library-evolution -module-name UsesCLibrary -emit-module-path %t/artifacts/UsesCLibrary.swiftmodule -emit-module-interface-path %t/artifacts/UsesCLibrary.swiftinterface -I %S/Inputs

// Make sure the library itself type-checks with C++ interop enabled.
// RUN: %target-swift-frontend -typecheck -verify -enable-library-evolution -cxx-interoperability-mode=default -module-name UsesCLibrary %t/uses-c-library.swift -I %S/Inputs

// Make sure the module interface can be type-checked with C++ interop enabled.
// RUN: %target-swift-frontend -typecheck-module-from-interface -cxx-interoperability-mode=default %t/artifacts/UsesCLibrary.swiftinterface -I %S/Inputs

// Make sure we can build a Swift executable that uses the library and enables C++ interop.
// RUN: %target-swift-frontend -typecheck -cxx-interoperability-mode=default -module-name Main %t/main.swift -I %t/artifacts -I %S/Inputs

//--- uses-c-library.swift

// expected-no-diagnostics

import MyCLibrary

public func getMyCStruct() -> MyCStruct {
  return MyCStruct()
}

extension MyCStruct {
  @inlinable public var y: CInt {
    get {
      return self.x
    }
  }

  @inlinable public var anotherInstanceOfSelf: MyCStruct {
    get {
      return MyCStruct(x: self.x + 1)
    }
  }
}

public func getMyCEnum() -> MyCEnum {
  return MCE_One
}

public func getMyCFixedEnum() -> MyCFixedEnum {
  return MCFE_One
}

public func getMyCStructWithArrays() -> MyCStructWithArrays {
  return MyCStructWithArrays()
}

@inlinable
public func getScalar(_ s: MyCStructWithArrays) -> CInt {
  return s.scalar
}

@inlinable
public func getArray(_ s: MyCStructWithArrays) -> (CInt, CInt) {
  return s.array
}

@export(implementation)
public func getArrayExported(_ s: MyCStructWithArrays) -> (CInt, CInt) {
  return s.array
}

@inlinable
public func getMatrixElement(_ s: MyCStructWithArrays) -> CInt {
  return s.matrix.1.2
}

@inlinable
public func getStructArrayElement(_ s: MyCStructWithArrays) -> CInt {
  return s.structs.0.x
}

@inlinable
public func getStringArray(_ s: MyCStructWithArrays) -> (UnsafePointer<CChar>?, UnsafePointer<CChar>?) {
  return s.strings
}

@inlinable
public func setArray(_ s: inout MyCStructWithArrays) {
  s.array = (1, 2)
}

//--- main.swift

import UsesCLibrary

let _ = getMyCStruct()
let _ = getMyCStruct().y
let _ = getMyCStruct().anotherInstanceOfSelf
let _ = getMyCEnum()
let _ = getMyCFixedEnum()
var withArrays = getMyCStructWithArrays()
let _ = getScalar(withArrays)
let _ = getArray(withArrays)
let _ = getArrayExported(withArrays)
let _ = getMatrixElement(withArrays)
let _ = getStructArrayElement(withArrays)
let _ = getStringArray(withArrays)
setArray(&withArrays)
