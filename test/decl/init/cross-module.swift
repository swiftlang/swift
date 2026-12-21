// RUN: %empty-directory(%t)

// RUN: %target-swift-frontend -emit-module -enable-library-evolution -emit-module-path=%t/resilient_struct.swiftmodule -module-name=resilient_struct %S/../../Inputs/resilient_struct.swift
// RUN: %target-swift-frontend -emit-module -enable-library-evolution -emit-module-path=%t/resilient_protocol.swiftmodule -module-name=resilient_protocol %S/../../Inputs/resilient_protocol.swift
// RUN: %target-swift-frontend -emit-module -emit-module-path=%t/nonresilient_struct.swiftmodule -module-name=nonresilient_struct %S/../../Inputs/resilient_struct.swift

// RUN: %target-swift-frontend -typecheck -swift-version 4 -verify -verify-ignore-unrelated -I %t %s
// RUN: %target-swift-frontend -typecheck -swift-version 4 -verify -verify-ignore-unrelated -enable-library-evolution -I %t %s -verify-additional-prefix library-evolution-

// RUN: %target-swift-frontend -typecheck -swift-version 5 -verify -verify-ignore-unrelated -I %t %s -verify-additional-prefix swift5-
// RUN: %target-swift-frontend -typecheck -swift-version 5 -verify -verify-ignore-unrelated -enable-library-evolution -I %t %s -verify-additional-prefix swift5- -verify-additional-prefix library-evolution-

import resilient_struct
import resilient_protocol
import nonresilient_struct // expected-library-evolution-warning {{module 'nonresilient_struct' was not compiled with library evolution support; using it means binary compatibility for 'main' can't be guaranteed}}

// Size is not @frozen, so we cannot define a new designated initializer
extension resilient_struct.Size {
  init(ww: Int, hh: Int) {
    self.w = ww
    self.h = hh // expected-error {{'let' property 'h' may not be initialized directly; use "self.init(...)" or "self = ..." instead}}
  }

  // This is OK
  init(www: Int, hhh: Int) {
    self.init(w: www, h: hhh)
  }

  // This is OK
  init(other: resilient_struct.Size) {
    self = other
  }
}

extension nonresilient_struct.Size {
  init(ww: Int, hh: Int) {
    self.w = ww
    self.h = hh // expected-swift5-error {{'let' property 'h' may not be initialized directly; use "self.init(...)" or "self = ..." instead}}
  }
}

// Protocol extension initializers are OK too
extension OtherResilientProtocol {
  public init(other: Self) {
    self = other
  }
}
