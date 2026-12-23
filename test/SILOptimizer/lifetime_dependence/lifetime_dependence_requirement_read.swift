// RUN: %target-swift-emit-silgen -enable-experimental-feature Lifetimes %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -verify -enable-library-evolution -enable-experimental-feature Lifetimes %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -verify -verify-additional-prefix fragile- -enable-experimental-feature Lifetimes %s -o /dev/null

// REQUIRES: swift_feature_Lifetimes

// A protocol requirement that declares only a 'get' but has a ~Copyable result
// is read through a synthesized 'read' coroutine. That coroutine has the
// dependence of the requirement's 'get', so the witness thunk for a conformer's
// 'get' with the same dependence is accepted.

public protocol MutableContainer: ~Copyable, ~Escapable {
  associatedtype SubContainer: MutableContainer, ~Copyable, ~Escapable

  subscript(slice range: Range<Int>) -> SubContainer {
    @_lifetime(&self) mutating get
  }
}

@frozen
public struct MutableView: MutableContainer, ~Copyable, ~Escapable {
  @usableFromInline let base: UnsafeMutableRawPointer

  @_lifetime(borrow base)
  @inlinable init(unchecked base: UnsafeMutableRawPointer) {
    self.base = base
  }

  // CHECK-LABEL: sil {{.*}}[thunk] [ossa] @$s{{.*}}MutableView{{.*}}slice{{.*}}cirTW :
  // CHECK-SAME: @lifetime(copy 1) @inout {{.*}}) -> @lifetime(borrow address_for_deps 1) @yields
  public subscript(slice range: Range<Int>) -> MutableView {
    @_lifetime(&self)
    @_alwaysEmitIntoClient mutating get {
      return _overrideLifetime(MutableView(unchecked: base + range.lowerBound),
                               mutating: &self)
    }
  }
}

public protocol ImmortalProjecting: ~Copyable, ~Escapable {
  associatedtype Projected: ~Copyable, ~Escapable

  var immortal: Projected {
    @_lifetime(immortal) get
  }
}

public struct ImmortalProjector: ImmortalProjecting, ~Copyable, ~Escapable {
  // FIXME: rdar://195575847 The witness thunk for 'read' yields the witness's
  // loadable yield through a 'store_borrow', which is diagnosed as an escape.
  // With library evolution, 'ImmortalProjector' is address-only, so the thunk
  // yields the witness's address.
  public var immortal: MutableView {
    // expected-fragile-error@-1 {{lifetime-dependent value escapes its scope}}
    // expected-fragile-note@-2 {{it depends on the lifetime of an argument of}}
    // expected-fragile-note@-3 {{this use causes the lifetime-dependent value to escape}}
    @_lifetime(immortal)
    get { fatalError() }
  }
}
