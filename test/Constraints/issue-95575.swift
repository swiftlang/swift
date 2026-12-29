// RUN: %target-typecheck-verify-swift

// https://github.com/swiftlang/swift/issues/95575
// Model DispatchTime.now() competing with two clock types whose 'now'
// is a property. Only the first overload produces the expected result.
struct Deadline {
  static func now() -> Deadline { Deadline() }
}
struct ClockA { static let now = ClockA() }
struct ClockB { static let now = ClockB() }

infix operator +++
func +++ (lhs: Deadline, rhs: Int) -> Deadline { lhs }
func +++ (lhs: ClockA, rhs: Int) -> ClockA { lhs }
func +++ (lhs: ClockB, rhs: Int) -> ClockB { lhs }

func schedule(_ deadline: Deadline) {}

schedule(.now +++ 1)
// expected-error@-1 {{member 'now()' is a function that produces expected type 'Deadline'; did you mean to call it?}} {{14-14=()}}
schedule(.now() +++ 1)
let _: ClockA = .now +++ 1
