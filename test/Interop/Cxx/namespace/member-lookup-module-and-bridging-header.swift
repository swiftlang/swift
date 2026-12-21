// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Members of a C++ namespace that is declared in a Clang module and reopened
// in the bridging header are found from both declarations, whether the
// bridging header is parsed from source or loaded from a PCH.

// RUN: %target-swift-frontend -typecheck -verify -I %t/Inputs %t/main.swift \
// RUN:   -cxx-interoperability-mode=default -module-cache-path %t/cache \
// RUN:   -import-objc-header %t/Inputs/bridging.h

// RUN: %target-swift-frontend -emit-pch -o %t/bridging.pch \
// RUN:   %t/Inputs/bridging.h -I %t/Inputs \
// RUN:   -cxx-interoperability-mode=default -module-cache-path %t/cache
// RUN: %target-swift-frontend -typecheck -verify -I %t/Inputs %t/main.swift \
// RUN:   -cxx-interoperability-mode=default -module-cache-path %t/cache \
// RUN:   -import-objc-header %t/bridging.pch

//--- Inputs/module.modulemap
module InModule {
  header "in-module.h"
  requires cplusplus
}

//--- Inputs/in-module.h
#pragma once
namespace ns {
inline int fromModule() { return 1; }
struct ModuleStruct {
  int value() const { return 2; }
};
namespace nested {
inline int nestedFromModule() { return 3; }
}
} // namespace ns

//--- Inputs/bridging.h
#include "in-module.h"

namespace ns {
inline int fromBridgingHeader() { return 4; }
struct BridgingHeaderStruct {
  int value() const { return 5; }
};
namespace nested {
inline int nestedFromBridgingHeader() { return 6; }
}
} // namespace ns

//--- main.swift
import InModule

func use() {
  let _: CInt = ns.fromModule()
  let _: CInt = ns.fromBridgingHeader()
  let _: CInt = ns.ModuleStruct().value()
  let _: CInt = ns.BridgingHeaderStruct().value()
  let _: CInt = ns.nested.nestedFromModule()
  let _: CInt = ns.nested.nestedFromBridgingHeader()
}

func missing() {
  _ = ns.doesNotExist() // expected-error {{type 'ns' has no member 'doesNotExist'}}
}
