// RUN: %target-swift-frontend -emit-silgen %s -module-name abi_attr | %FileCheck %s
// RUN: %target-swift-frontend -emit-silgen %s -module-name abi_attr | %target-sil-opt -module-name abi_attr | %FileCheck %s

// The ABI-only counterpart of a stored property must print without
// `@_hasStorage`, which `@abi` forbids, so that the SIL can be parsed back.

// CHECK-LABEL: public struct S {
public struct S {
  // CHECK: @abi(var abiVar: Int)
  // CHECK-NEXT: @_hasStorage @_hasInitialValue public var stored: Int
  @abi(var abiVar: Int)
  public var stored: Int = 0

  // CHECK: @abi(let abiLet: Int)
  // CHECK-NEXT: @_hasStorage @_hasInitialValue public let storedLet: Int
  @abi(let abiLet: Int)
  public let storedLet: Int = 0

  // CHECK: @abi(static var abiStatic: Int)
  // CHECK-NEXT: @_hasStorage @_hasInitialValue public static var storedStatic: Int
  @abi(static var abiStatic: Int)
  public static var storedStatic: Int = 0
}

// CHECK-LABEL: public class C {
public class C {
  // FIXME: Make this property non-final. sil-opt rejects the vtable entry for
  // the `modify` accessor of a non-final stored property, with or without
  // `@abi`: `yields` requires '-enable-experimental-feature CoroutineFunctions'.
  // CHECK: @abi(final var abiVar: Int)
  // CHECK-NEXT: @_hasStorage @_hasInitialValue public final var stored: Int
  @abi(final var abiVar: Int)
  public final var stored: Int = 0

  // CHECK: @abi(final let abiLet: Int)
  // CHECK-NEXT: @_hasStorage @_hasInitialValue public final let storedLet: Int
  @abi(let abiLet: Int)
  public let storedLet: Int = 0

  init() {}
}
