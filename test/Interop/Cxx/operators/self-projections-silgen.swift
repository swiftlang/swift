// RUN: rm -rf %t
// RUN: split-file %s %t
// RUN: %target-swift-emit-silgen -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default %t%{fs-sep}test.swift | %FileCheck %s

// Synthesized accessors must pass the caller's storage to C++ operators that
// return pointers into '*this', not a copy that dies when the accessor returns.
// An alloc_stack in the accessor would be exactly such a copy: a by-value
// 'self' spilled to a temporary to get an address for 'this', deallocated
// before the returned pointer is used.

// CHECK-LABEL: sil shared [transparent] [serialized] [ossa] @$sSo13InlineStorageVySPys6UInt32VGSgs5Int32Vcig : $@convention(method) (Int32, @in_guaranteed InlineStorage) -> Optional<UnsafePointer<UInt32>> {
// CHECK:       bb0(%0 : $Int32, [[SELF:%.*]] : $*InlineStorage):
// CHECK-NOT:     alloc_stack
// CHECK:         apply {{%.*}}(%0, [[SELF]]) : $@convention(cxx_method)
// CHECK:       } // end sil function '$sSo13InlineStorageVySPys6UInt32VGSgs5Int32Vcig'

// CHECK-LABEL: sil shared [transparent] [serialized] [ossa] @$sSo13InlineStorageV7pointeeSPys6UInt32VGSgvg : $@convention(method) (@in_guaranteed InlineStorage) -> Optional<UnsafePointer<UInt32>> {
// CHECK:       bb0([[SELF:%.*]] : $*InlineStorage):
// CHECK-NOT:     alloc_stack
// CHECK:         apply {{%.*}}([[SELF]]) : $@convention(cxx_method)
// CHECK:       } // end sil function '$sSo13InlineStorageV7pointeeSPys6UInt32VGSgvg'

// A const operator gives a non-mutating setter, which takes 'self' by value
// unless it is addressable.
// CHECK-LABEL: sil shared [transparent] [serialized] [ossa] @$sSo20InlineMutableStorageV{{.*}}cis : $@convention(method) (UInt32, Int32, @in_guaranteed InlineMutableStorage) -> () {
// CHECK:       bb0(%0 : $UInt32, %1 : $Int32, [[SELF:%.*]] : $*InlineMutableStorage):
// CHECK-NOT:     alloc_stack
// CHECK:         apply {{%.*}}(%1, [[SELF]]) : $@convention(cxx_method)
// CHECK:       } // end sil function '$sSo20InlineMutableStorageV{{.*}}cis'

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

/// A const operator returning a writable reference into '*this'.
struct InlineMutableStorage {
  mutable unsigned storage[4] = {1, 2, 3, 4};
  unsigned &operator[](int i) const { return storage[i]; }
};

//--- test.swift
import SelfProjections

public func readSubscript(_ s: InlineStorage) -> UInt32 {
  return s[2]!.pointee
}

public func readPointee(_ s: InlineStorage) -> UInt32 {
  return s.pointee!.pointee
}

public func writeSubscript(_ s: InlineMutableStorage) {
  s[2] = 5
}
