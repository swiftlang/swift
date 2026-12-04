// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-ir -g -primary-file %t/Primary.swift %t/Secondary.swift -module-name Test -debug-forbid-typecheck-prefix NOTYPECHECK -o /dev/null
// RUN: %target-swift-frontend -emit-ir -g -primary-file %t/Primary.swift %t/Secondary.swift -module-name Test -debug-forbid-typecheck-prefix NOTYPECHECK -o /dev/null -enable-library-evolution -experimental-lazy-typecheck
// RUN: %target-swift-frontend -emit-ir -g -primary-file %t/Primary.swift %t/Secondary.swift -module-name Test -debug-forbid-typecheck-prefix NOTYPECHECK -o /dev/null -enable-library-evolution -experimental-lazy-typecheck -experimental-skip-non-exportable-decls
// RUN: %target-swift-frontend -emit-silgen -primary-file %t/Primary.swift %t/Secondary.swift -module-name Test -debug-forbid-typecheck-prefix NOTYPECHECK -o /dev/null -experimental-skip-non-inlinable-function-bodies-without-types

// Emission of a primary should almost never require the type-checking of a
// function body in a seconday.

//--- Secondary.swift

public protocol P {}

public struct SecondaryStruct: P {
  public init() {
    _ = NOTYPECHECK_init
  }

  public func method() -> Int {
    return NOTYPECHECK_method
  }

  public var computed: Int {
    get { return NOTYPECHECK_getter }
    set { _ = NOTYPECHECK_setter }
  }

  public subscript(index: Int) -> Int {
    return NOTYPECHECK_subscript
  }

  public var opaqueProperty: some P {
    _ = NOTYPECHECK_opaqueProperty
    return SecondaryStruct()
  }
}

public class SecondaryClass {
  public init() {
    _ = NOTYPECHECK_classInit
  }

  public func method() -> Int {
    return NOTYPECHECK_classMethod
  }
}

public func secondaryFunction() -> Int {
  return NOTYPECHECK_function
}

public func secondaryOpaqueFunction() -> some P {
  _ = NOTYPECHECK_opaqueFunction
  return SecondaryStruct()
}

@inlinable public func secondaryInlinableFunction() -> Int {
  return NOTYPECHECK_inlinableFunction
}

@inlinable public func secondaryInlinableOpaqueFunctionWithNestedType() -> some P {
  struct Nested: P {}
  _ = NOTYPECHECK_inlinableOpaqueFunctionWithNestedType
  return Nested()
}

@_alwaysEmitIntoClient public func secondaryAlwaysEmitIntoClientFunction() -> Int {
  return NOTYPECHECK_alwaysEmitIntoClientFunction
}

@_transparent public func secondaryTransparentFunction() -> Int {
  return NOTYPECHECK_transparentFunction
}

public func secondaryGenericFunction<T>(_ value: T) -> T {
  _ = NOTYPECHECK_genericFunction
  return value
}

//--- Primary.swift

public protocol HasMethod {
  func method() -> Int
}

extension SecondaryStruct: HasMethod {}

public func usesSecondaryDecls() {
  _ = secondaryFunction()
  _ = secondaryOpaqueFunction()
  _ = secondaryInlinableFunction()
  _ = secondaryAlwaysEmitIntoClientFunction()
  _ = secondaryTransparentFunction()
  _ = secondaryGenericFunction(0)

  var value = SecondaryStruct()
  _ = value.method()
  value.computed = value.computed
  _ = value[0]
  _ = value.opaqueProperty

  let object = SecondaryClass()
  _ = object.method()
}

@inlinable public func inlinableUsesSecondaryDecls() -> Int {
  _ = secondaryInlinableOpaqueFunctionWithNestedType()
  return secondaryInlinableFunction() + SecondaryStruct().method()
}
