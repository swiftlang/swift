// RUN: %target-swift-emit-silgen %s -I %S/Inputs -cxx-interoperability-mode=default | %FileCheck %s

// Inherited member whose type failed to import must not crash.

import InheritedInvalidStaticMember

public func passThrough(_ d: Derived) -> Derived {
  return d
}

// CHECK: sil [ossa] @$s{{.*}}11passThrough{{.*}}
