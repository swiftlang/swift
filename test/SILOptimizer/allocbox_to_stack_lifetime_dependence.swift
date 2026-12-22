// RUN: %target-swift-frontend -emit-sil -O -enable-experimental-feature Lifetimes -module-name main %s | %FileCheck %s

// REQUIRES: swift_feature_Lifetimes

// With optimizations, borrowing a non-escapable value from a noncopyable local variable must not keep
// the variable in a heap box.

public struct View: ~Escapable {
  let x: Int

  @_lifetime(immortal)
  init(x: Int) { self.x = x }
}

public struct NC: ~Copyable {
  var x: Int

  public init(x: Int) { self.x = x }

  public var view: View {
    @_lifetime(borrow self)
    get { _overrideLifetime(View(x: x), borrowing: self) }
  }

  deinit {
    print("deinit")
  }
}

@inline(never)
func use(_ v: borrowing View) {}

// CHECK-LABEL: sil {{.*}}@$s4main13borrowFromLetyySiF :
// CHECK-NOT:     alloc_box
// CHECK-LABEL: } // end sil function '$s4main13borrowFromLetyySiF'
public func borrowFromLet(_ n: Int) {
  let nc = NC(x: n)
  let v = nc.view
  use(v)
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -O -enable-experimental-feature Lifetimes -module-name main %s > /dev/null
