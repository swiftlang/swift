// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Within the module that defines it, a resilient enum with no cases is
// uninhabited except in inlinable code. Without library evolution, it's
// uninhabited everywhere.
// RUN: %target-swift-frontend -emit-sil -verify -parse-as-library -swift-version 5 -module-name Lib %t/Lib.swift -o /dev/null -D INLINABLE_ERRORS -verify-additional-prefix no-evolution-
// RUN: %target-swift-frontend -emit-sil -verify -parse-as-library -swift-version 5 -module-name Lib %t/Lib.swift -o /dev/null -D INLINABLE_ERRORS -enable-library-evolution -verify-additional-prefix evolution-

// Outside of the module that defines it, a resilient enum with no cases is
// inhabited, because a future version of the module may add cases.
// RUN: %target-swift-frontend -emit-module -parse-as-library -swift-version 5 -module-name Lib %t/Lib.swift -emit-module-path %t/Lib.swiftmodule -enable-library-evolution
// RUN: %target-swift-frontend -typecheck -verify -swift-version 5 -I %t %t/ClientTypeCheck.swift
// RUN: %target-swift-frontend -emit-sil -verify -swift-version 5 -I %t %t/ClientSIL.swift -o /dev/null

// The Objective-C interface of a declaration has no use site, so it treats the
// enum the way the module that defines the enum does.
// RUN: %if objc_interop %{ %target-swift-frontend -emit-module -verify -parse-as-library -swift-version 5 -module-name LibObjC -I %t %t/LibObjC.swift -emit-module-path %t/LibObjC.swiftmodule -enable-library-evolution %}
// RUN: %if objc_interop %{ %target-swift-frontend -typecheck -verify -swift-version 5 -I %t %t/ClientObjC.swift %}

//--- Lib.swift

public enum NonFrozenEmpty: Error {}

@frozen public enum FrozenEmpty: Error {}

public func crash() -> NonFrozenEmpty { fatalError() }

public func crashFrozen() -> FrozenEmpty { fatalError() }

public func parameterSameModule(_ e: NonFrozenEmpty) -> Int {}

public func switchSameModule(_ e: NonFrozenEmpty?) -> Int {
  guard let e else { return 0 }
  switch e {}
}

public func guardSameModule(_ b: Bool) -> Int {
  guard b else { crash() }
  return 0
}

public func ifExpressionSameModule(_ b: Bool) -> Int {
  if b { 0 } else { crash() }
}

#if INLINABLE_ERRORS
@inlinable
public func parameterInlinable(_ e: NonFrozenEmpty) -> Int {}
// expected-evolution-error@-1 {{missing return in global function expected to return 'Int'}}
#endif

@inlinable
public func switchInlinable(_ e: NonFrozenEmpty?) -> Int {
  guard let e else { return 0 }
  switch e {}
  // expected-evolution-warning@-1 {{switch covers known cases, but 'NonFrozenEmpty' may have additional unknown values}}
  // expected-evolution-note@-2 {{handle unknown values using "@unknown default"}}
}

@inlinable
public func parameterFrozenInlinable(_ e: FrozenEmpty) -> Int {}

//--- ClientTypeCheck.swift

import Lib

func switchNoCases(_ e: NonFrozenEmpty?) -> Int {
  guard let e else { return 0 }
  switch e {}
  // expected-warning@-1 {{switch covers known cases, but 'NonFrozenEmpty' may have additional unknown values}}
  // expected-note@-2 {{handle unknown values using "@unknown default"}}
}

func switchUnknownDefault(_ e: NonFrozenEmpty) -> Int {
  switch e {
  @unknown default: return 0
  }
}

func switchFrozen(_ e: FrozenEmpty?) -> Int {
  guard let e else { return 0 }
  switch e {}
}

func switchOptional(_ o: NonFrozenEmpty?) -> Int {
  switch o {
  // expected-error@-1 {{switch must be exhaustive}}
  // expected-note@-2 {{add missing case: '.some(_)'}}
  case nil: return 0
  }
}

func switchOptionalFrozen(_ o: FrozenEmpty?) -> Int {
  switch o {
  case nil: return 0
  }
}

func ifExpression(_ b: Bool) -> Int {
  if b { 0 } else { crash() }
  // expected-error@-1 {{cannot convert value of type 'NonFrozenEmpty' to specified type 'Int'}}
}

func ifExpressionFrozen(_ b: Bool) -> Int {
  if b { 0 } else { crashFrozen() }
}

func discardResult() {
  crash()
  // expected-warning@-1 {{result of call to 'crash()' is unused}}
  crashFrozen()
}

enum OnlyUnavailableCase {
  @available(*, unavailable) case a
}

func switchOnlyUnavailableCase(_ e: OnlyUnavailableCase) -> Int {
  switch e {}
  // expected-warning@-1 {{switch covers known cases, but 'OnlyUnavailableCase' may have additional unknown values}}
}

//--- ClientSIL.swift

import Lib

func parameter(_ e: NonFrozenEmpty) -> Int {}
// expected-error@-1 {{missing return in global function expected to return 'Int'}}

func parameterFrozen(_ e: FrozenEmpty) -> Int {}

func guardCrash(_ b: Bool) -> Int {
  guard b else { _ = crash() }
  // expected-error@-1 {{'guard' body must not fall through, consider using a 'return' or 'throw' to exit the scope}}
  return 0
}

func guardCrashFrozen(_ b: Bool) -> Int {
  guard b else { crashFrozen() }
  return 0
}

//--- LibObjC.swift

import Foundation
import Lib

@objc public protocol FailingProtocol {
  func fail() -> NonFrozenEmpty
}

//--- ClientObjC.swift

import Foundation
import Lib
import LibObjC

class FailingWitness: FailingProtocol {
  func fail() -> NonFrozenEmpty { fatalError() }
}

class FailingClass {
  @objc func fail() -> NonFrozenEmpty { fatalError() }
}
