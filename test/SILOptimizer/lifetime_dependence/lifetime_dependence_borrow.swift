// RUN: %target-swift-frontend %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -sil-verify-all \
// RUN:   -module-name test \
// RUN:   -enable-experimental-feature Lifetimes
// RUN: %target-swift-frontend -enable-lifetime-resolution %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -sil-verify-all \
// RUN:   -module-name test \
// RUN:   -enable-experimental-feature Lifetimes

// REQUIRES: swift_feature_Lifetimes

// Some container-ish thing.
struct CN: ~Copyable {
  let p: UnsafeRawPointer
  let i: Int
}

// Some Bufferview-ish thing.
struct BV : ~Escapable {
  let p: UnsafeRawPointer
  let i: Int

  public var isEmpty: Bool { i == 0 }

  @_lifetime(borrow p)
  init(_ p: UnsafeRawPointer, _ i: Int) {
    self.p = p
    self.i = i
  }

  init(_ cn: borrowing CN) {
    self.p = cn.p
    self.i = cn.i
  }
}

// Some MutableBufferview-ish thing.
struct MBV : ~Escapable, ~Copyable {
  let p: UnsafeRawPointer
  let i: Int
  
  @_lifetime(borrow p)
  init(_ p: UnsafeRawPointer, _ i: Int) {
    self.p = p
    self.i = i
  }

  // Requires a borrow.
  @_lifetime(copy self)
  borrowing func getBV() -> BV {
    let bv = BV(p, i)
    return _overrideLifetime(bv, copying: self)
  }
}

// Nonescapable wrapper.
struct NEBV : ~Escapable {
  var bv: BV

  @_lifetime(copy bv)
  init(_ bv: consuming BV) {
    self.bv = bv
  }
}

// Propagate a borrow.
@_lifetime(copy container)
func bv_get_borrow(container: borrowing MBV) -> BV {
  container.getBV()
}

// Copy a borrow.
@_lifetime(copy container)
func bv_get_copy(container: borrowing MBV) -> BV {
  return container.getBV()
}

// Recognize nested accesses as part of the same dependence scope.
@_lifetime(copy container)
func bv_get_mutate(container: inout MBV) -> BV {
  container.getBV()
}

// Create and decompose a nonescapable aggregate.
@_lifetime(borrow cn)
func ne_wrap_and_extract_member(cn: borrowing CN) -> BV {
  let bv = BV(cn)
  let ne = NEBV(bv)
  return ne.bv
}
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -emit-sil -o /dev/null -verify -sil-verify-all -module-name test -enable-experimental-feature Lifetimes
// RUN: %target-swift-frontend -enable-sil-opaque-values -enable-lifetime-resolution %s -emit-sil -o /dev/null -verify -sil-verify-all -module-name test -enable-experimental-feature Lifetimes
