// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -emit-module-path %t/unsafe_swift_decls.swiftmodule %S/Inputs/unsafe_swift_decls.swift

// RUN: %target-typecheck-verify-swift -Waudit StrictMemorySafety -Waudit AlwaysUnsafe -strict-memory-safety -enable-experimental-feature AlwaysUnsafeAttribute -strict-concurrency=complete -I %t

// REQUIRES: concurrency
// REQUIRES: swift_feature_AlwaysUnsafeAttribute

@preconcurrency import unsafe_swift_decls
// expected-warning@-1 {{'@preconcurrency' import is not memory-safe because it can silently introduce data races; add '@unsafe' to indicate that this is unsafe}}

@unsafe
@preconcurrency import unsafe_swift_decls
// expected-suppressed-warning@-1 {{'@preconcurrency' import is not memory-safe because it can silently introduce data races; add '@unsafe' to indicate that this is unsafe}}

class Super {
  func virtual() { preconditionFailure() } // expected-note {{overridden declaration is here}}
  // expected-suppressed-note@-1 {{overridden declaration is here}}
}

class Sub: Super { // expected-note {{make class 'Sub' '@unsafe' to allow unsafe overrides of safe superclass methods}}
  @unsafe override func virtual() { preconditionFailure() } // expected-warning {{override of safe instance method with unsafe instance method}}
}

@unsafe
class UnsafeSub: Super {
  @unsafe override func virtual() { preconditionFailure() } // expected-suppressed-warning {{override of safe instance method with unsafe instance method}}
}

protocol P {
  func safeFunc()
}

struct PImpl : P { // expected-warning {{conformance of 'PImpl' to protocol 'P' involves unsafe code; use '@unsafe' to indicate that the conformance is not memory-safe}}
  @unsafe func safeFunc() { preconditionFailure() } // expected-note {{unsafe instance method 'safeFunc()' cannot satisfy safe requirement}}
}

struct UnsafePImpl : @unsafe P { // expected-suppressed-warning {{conformance of 'UnsafePImpl' to protocol 'P' involves unsafe code; use '@unsafe' to indicate that the conformance is not memory-safe}}
  @unsafe func safeFunc() { preconditionFailure() } // expected-suppressed-note {{unsafe instance method 'safeFunc()' cannot satisfy safe requirement}}
}

@unsafe
class UnsafeBase {}

class Derived : UnsafeBase { // expected-warning {{class 'Derived' has superclass involving unsafe type 'UnsafeBase'}}
}

@unsafe
class UnsafeDerived : UnsafeBase { // expected-suppressed-warning {{class 'UnsafeDerived' has superclass involving unsafe type 'UnsafeBase'}}
}

@safe
class SafeDerived : UnsafeBase { // expected-suppressed-warning {{class 'SafeDerived' has superclass involving unsafe type 'UnsafeBase'}}
}

@unsafe
struct UnsafeTypeWithUnsafeStorage { // expected-suppressed-warning {{struct 'UnsafeTypeWithUnsafeStorage' has storage involving unsafe types}}
  // No notes with fixits for suppressed warnings.
  var x: UnsafeRawPointer // expected-suppressed-note {{property 'x' involves unsafe type 'UnsafeRawPointer'}}
}

@safe
struct SafeTypeWithUnsafeStorage { // expected-suppressed-warning {{struct 'SafeTypeWithUnsafeStorage' has storage involving unsafe types}}
  // No notes with fixits for suppressed warnings.
  var x: UnsafeRawPointer // expected-suppressed-note {{property 'x' involves unsafe type 'UnsafeRawPointer'}}
}

struct TypeWithUnsafeStorage { // expected-warning {{struct 'TypeWithUnsafeStorage' has storage involving unsafe types}}
  // expected-note@-1 {{add '@unsafe' if this type is also unsafe to use}}
  // expected-note@-2 {{add '@safe' if this type encapsulates the unsafe storage in a safe interface}}
  var x: UnsafeRawPointer // expected-note {{property 'x' involves unsafe type 'UnsafeRawPointer'}}
}
