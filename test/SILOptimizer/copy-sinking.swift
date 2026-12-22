// RUN: %target-swift-frontend -O -emit-sil %s -o /dev/null

// CopySinking must not remove the copy of an owned value which is consumed by a `checked_cast_br`
// if that value is still borrowed at the cast. Here the switch subject is borrowed across the
// `as?` cast in the case body. This used to fail the ownership verifier with a
// "consuming post-dominance failure" (a leak of `b`).

public class Base {}
public final class Derived: Base {}

public func castInSwitchCase(_ b: consuming Base) -> Derived {
  switch b {
  case is Derived:
    guard let d = b as? Derived else { fatalError() }
    return d
  default:
    fatalError()
  }
}

@inline(never)
func makeBase() -> Base { Derived() }

@inline(never)
func takeDerived(_ d: Derived) {}

@inline(never)
func takeBase(_ b: Base) {}

public func castLocalInSwitchCase() {
  let b = makeBase()
  switch b {
  case is Derived:
    guard let d = b as? Derived else { fatalError() }
    takeDerived(d)
  default:
    takeBase(b)
  }
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -emit-sil %s -o /dev/null
