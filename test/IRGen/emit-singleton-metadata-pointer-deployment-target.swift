// RUN: %target-swift-frontend -target %target-swift-6.1-abi-triple -emit-ir %s | %FileCheck %s --check-prefix=OLD
// RUN: %target-swift-frontend -target %target-swift-6.2-abi-triple -emit-ir %s | %FileCheck %s --check-prefix=NEW

// Runtimes before 6.2 misread the singleton metadata pointer flag as
// HasCanonicalMetadataPrespecializations, so it must not be emitted when
// deploying to them.

// REQUIRES: OS=macosx

// OLD: @"$s4main23PrivateNongenericStructVMn" =
// OLD-SAME: hidden constant <{ i32, i32, i32, i32, i32, i32, i32 }>
// -- flags: struct, unique
// OLD-SAME: <{ i32 81,

// NEW: @"$s4main23PrivateNongenericStructVMn" =
// NEW-SAME: hidden constant <{ i32, i32, i32, i32, i32, i32, i32, i32 }>
// -- flags: struct, unique, has singleton metadata pointer
// NEW-SAME: <{ i32 524369,

internal struct PrivateNongenericStruct {}
