// RUN: %target-swift-frontend -Osize -enable-library-evolution -enable-experimental-feature Lifetimes -module-name M -emit-sil %s | %FileCheck %s
// RUN: %target-swift-frontend -O -enable-library-evolution -enable-experimental-feature Lifetimes -module-name M -emit-sil %s | %FileCheck %s

// REQUIRES: swift_feature_Lifetimes

// TempRValueElimination must not move a load from a borrow accessor result past the end of the
// lifetime of the accessor's self, even if self is only non-trivial because it is non-Escapable.
// This resulted in an ownership verifier error.

public class C {}

@frozen
public struct MySpan<T>: ~Escapable {
  let p: UnsafePointer<T>

  @_lifetime(borrow p)
  init(p: UnsafePointer<T>) { self.p = p }

  public subscript(i: Int) -> T {
    @inline(never)
    @_unsafeSelfDependentResult
    borrow { unsafe p[i] }
  }
}

public struct S: ~Escapable {
  let registers: MySpan<C?>

  @_lifetime(copy registers)
  init(registers: borrowing MySpan<C?>) { self.registers = copy registers }

  // CHECK-LABEL: sil @$s1M1SV8hasValue2atSbSi_tF :
  // CHECK:         apply
  // CHECK-LABEL: } // end sil function '$s1M1SV8hasValue2atSbSi_tF'
  public func hasValue(at i: Int) -> Bool {
    registers[i] != nil
  }
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -Osize -enable-library-evolution -enable-experimental-feature Lifetimes -module-name M -emit-sil %s > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -enable-library-evolution -enable-experimental-feature Lifetimes -module-name M -emit-sil %s > /dev/null
