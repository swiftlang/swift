// RUN: rm -rf %t
// RUN: split-file %s %t
// RUN: %target-swift-emit-irgen -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default %t%{fs-sep}test.swift -Xcc -fignore-exceptions | %FileCheck %s

// A pointer returned by a C++ operator into '*this' must be read while the
// storage passed as 'this' is alive, i.e. before its lifetime ends.

// CHECK-LABEL: define {{.*}}swiftcc i32 @"$s4test13readSubscriptys6UInt32VSo13InlineStorageVF"(
// CHECK:         call void @llvm.lifetime.start.p0(ptr [[THIS:%[0-9]+]])
// CHECK:         [[PTR:%.*]] = {{call|invoke}} ptr @{{.*}}(ptr [[THIS]], i32 2)
// CHECK-NOT:     call void @llvm.lifetime.end.p0(ptr [[THIS]])
// CHECK:         [[ADDR:%.*]] = getelementptr inbounds nuw %Ts6UInt32V, ptr [[PTR]]
// CHECK-NOT:     call void @llvm.lifetime.end.p0(ptr [[THIS]])
// CHECK:         load i32, ptr [[ADDR]]
// CHECK:         call void @llvm.lifetime.end.p0(ptr [[THIS]])
// CHECK:       }

// CHECK-LABEL: define {{.*}}swiftcc i32 @"$s4test11readPointeeys6UInt32VSo13InlineStorageVF"(
// CHECK:         call void @llvm.lifetime.start.p0(ptr [[THIS:%[0-9]+]])
// CHECK:         [[PTR:%.*]] = {{call|invoke}} ptr @{{.*}}(ptr [[THIS]])
// CHECK-NOT:     call void @llvm.lifetime.end.p0(ptr [[THIS]])
// CHECK:         [[ADDR:%.*]] = getelementptr inbounds nuw %Ts6UInt32V, ptr [[PTR]]
// CHECK-NOT:     call void @llvm.lifetime.end.p0(ptr [[THIS]])
// CHECK:         load i32, ptr [[ADDR]]
// CHECK:         call void @llvm.lifetime.end.p0(ptr [[THIS]])
// CHECK:       }

//--- Inputs/module.modulemap
module SelfProjections {
  header "self-projections.h"
  requires cplusplus
}

//--- Inputs/self-projections.h
/// A trivially copyable type with operators returning pointers into '*this'.
struct InlineStorage {
  unsigned storage[4] = {1, 2, 3, 4};
  const unsigned *operator[](int i) const { return &storage[i]; }
  const unsigned *operator*() const { return &storage[1]; }
};

//--- test.swift
import SelfProjections

public func readSubscript(_ s: InlineStorage) -> UInt32 {
  return s[2]!.pointee
}

public func readPointee(_ s: InlineStorage) -> UInt32 {
  return s.pointee!.pointee
}
