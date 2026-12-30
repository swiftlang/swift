// RUN: %empty-directory(%t)
// RUN: %target-build-swift -Onone -module-name main %s -o %t/main.Onone
// RUN: %target-codesign %t/main.Onone
// RUN: %target-run %t/main.Onone | %FileCheck %s
// RUN: %target-build-swift -O -module-name main %s -o %t/main.O
// RUN: %target-codesign %t/main.O
// RUN: %target-run %t/main.O | %FileCheck %s

// REQUIRES: executable_test

class Open {}
final class Final {}
class Sub: Open {}
protocol P {}
class OpenP: P {}
@_marker protocol M {}
extension Open: M {}
extension Final: M {}
extension OpenP: M {}

@inline(never)
func castToAnyObject<T>(_ t: T.Type) -> AnyObject.Type? { t as? AnyObject.Type }

@inline(never)
func castToP<T>(_ t: T.Type) -> (any P.Type)? { t as? any P.Type }

@inline(never)
func castToError<T>(_ t: T.Type) -> (any Error.Type)? { t as? any Error.Type }

@inline(never)
func castToOpen<T>(_ t: T.Type) -> Open.Type? { t as? Open.Type }

@inline(never)
func castToExact<T, U>(_ t: T.Type, to: U.Type) -> U.Type? { t as? U.Type }

// CHECK: Open&Sendable -> AnyObject.Type: true
print("Open&Sendable -> AnyObject.Type: \(castToAnyObject((any Open & Sendable).self) != nil)")
// CHECK-NEXT: Open&M -> AnyObject.Type: true
print("Open&M -> AnyObject.Type: \(castToAnyObject((any Open & M).self) != nil)")
// CHECK-NEXT: OpenP&Sendable -> P.Type: true
print("OpenP&Sendable -> P.Type: \(castToP((any OpenP & Sendable).self) != nil)")
// CHECK-NEXT: Open&Sendable -> Open.Type: true
print("Open&Sendable -> Open.Type: \(castToOpen((any Open & Sendable).self) != nil)")
// CHECK-NEXT: Sub&Sendable -> Open.Type: true
print("Sub&Sendable -> Open.Type: \(castToOpen((any Sub & Sendable).self) != nil)")
// CHECK-NEXT: Open -> (Open&Sendable).Protocol: true
print("Open -> (Open&Sendable).Protocol: \(castToExact(Open.self, to: (any Open & Sendable).self) != nil)")
// CHECK-NEXT: Error&M -> Error.Type: true
print("Error&M -> Error.Type: \(castToError((any Error & M).self) != nil)")
// CHECK-NEXT: P&Sendable -> P.Protocol: true
print("P&Sendable -> P.Protocol: \(castToExact((any P & Sendable).self, to: (any P).self) != nil)")
// CHECK-NEXT: Sendable -> Any.Protocol: true
print("Sendable -> Any.Protocol: \(castToExact((any Sendable).self, to: Any.self) != nil)")
// CHECK-NEXT: AnyObject&Sendable -> AnyObject.Protocol: true
print("AnyObject&Sendable -> AnyObject.Protocol: \(castToExact((any AnyObject & Sendable).self, to: AnyObject.self) != nil)")

// Negative cases must remain false.
// CHECK-NEXT: Final&Sendable -> Open.Type: false
print("Final&Sendable -> Open.Type: \(castToOpen((any Final & Sendable).self) != nil)")
// CHECK-NEXT: Open&P&Sendable -> AnyObject.Type: false
print("Open&P&Sendable -> AnyObject.Type: \(castToAnyObject((any Open & P & Sendable).self) != nil)")
// CHECK-NEXT: AnyObject&Sendable -> AnyObject.Type: false
print("AnyObject&Sendable -> AnyObject.Type: \(castToAnyObject((any AnyObject & Sendable).self) != nil)")
