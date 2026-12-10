// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend-emit-module -emit-module-path %t/FakeDistributedActorSystems.swiftmodule -module-name FakeDistributedActorSystems -target %target-swift-5.7-abi-triple %S/Inputs/FakeDistributedActorSystems.swift
// RUN: %target-swift-frontend -module-name distributed_actor_accessors -emit-irgen -target %target-swift-5.7-abi-triple -I %t 2>&1 %s | %IRGenFileCheck %s -check-prefix CHECK-%target-import-type

// UNSUPPORTED: back_deploy_concurrency
// REQUIRES: concurrency
// REQUIRES: distributed

// REQUIRES: CPU=x86_64 || CPU=arm64

// UNSUPPORTED: OS=windows-msvc

import Distributed
import FakeDistributedActorSystems

@available(SwiftStdlib 5.5, *)
typealias DefaultDistributedActorSystem = FakeActorSystem

enum SimpleE : Codable {
case a
}

enum E : Codable {
case a, b, c
}

enum IndirectE : Codable {
  case empty
  indirect case test(_: Int)
}

final class Obj : Codable, Sendable {
  let x: Int

  init(x: Int) {
    self.x = x
  }
}

struct LargeStruct : Codable {
  var a: Int
  var b: Int
  var c: String
  var d: Double
}

@available(SwiftStdlib 5.7, *)
public distributed actor MyActor {
  distributed func simple1(_: Int) {
  }

  // `String` would be a direct result as a struct type
  distributed func simple2(_: Int) -> String {
    return ""
  }

  // `String` is an object that gets exploded into two parameters
  distributed func simple3(_: String) -> Int {
    return 42
  }

  // Enum with a single case are special because they have an empty
  // native schema so they are dropped from parameters/result.
  distributed func single_case_enum(_ e: SimpleE) -> SimpleE {
    return e
  }

  distributed func with_indirect_enums(_: IndirectE, _: Int) -> IndirectE {
    return .empty
  }

  // Combination of multiple arguments, reference type and indirect result
  //
  // Note: Tuple types cannot be used here is either position because they
  // cannot conform to protocols.
  distributed func complex(_: [Int], _: Obj, _: String?, _: LargeStruct) -> LargeStruct {
    fatalError()
  }

  // Combination of direct and indirect arguments involving generic arguments.
  distributed func genericArgs<T: Codable, U: Codable>(_: T, _: [U]) {
  }

  // `sending` arguments are passed at +1 (`@in` and `@owned`), so the target
  // takes ownership of the decoded values.
  distributed func sendingArgs<T: Codable>(_: sending T, _: sending Obj, _: Int) {
  }
}

@available(SwiftStdlib 5.7, *)
public distributed actor MyOtherActor {
  distributed func empty() {
  }
}

/// The distributed accessor (`TETF`) is a thin entry point: it binds the generic
/// arguments from the runtime provided buffers and calls the accessor body
/// (`TETwF`) emitted by SILGen, which decodes the arguments, calls the
/// distributed thunk (`TE`) and stores the result into the result buffer.

/// ---> Thunk, accessor and accessor body for `simple1`

// CHECK: define hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7simple1yySiYaKFTE"

// CHECK-LABEL: define linkonce_odr hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7simple1yySiYaKFTETF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[ARG_TYPES:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[SUBS:%[0-9]+]], ptr [[WITNESS_TABLES:%[0-9]+]], i64 [[NUM_WITNESS_TABLES:%[0-9]+]], ptr [[ACTOR:%[0-9]+]], ptr [[DECODER_TYPE:%[0-9]+]], ptr [[DECODER_PROTOCOL_WITNESS:%[0-9]+]])
// CHECK-NOT: decodeNextArgument
// CHECK: call {{.*}} @llvm.coro.suspend.async.sl_p0p0s({{.*}}, ptr @"$s27distributed_actor_accessors7MyActorC7simple1yySiYaKFTETwF", ptr {{%[0-9]+}}, ptr [[DECODER]], ptr [[RESULT_BUFF]], ptr [[ACTOR]], ptr [[DECODER_TYPE]], ptr [[DECODER_PROTOCOL_WITNESS]])
// CHECK: call void (ptr, i1, ...) @llvm.coro.end.async(

/// The body decodes an `Int` with statically known metadata and witness tables
/// and passes it to the thunk

// CHECK-LABEL: define internal swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7simple1yySiYaKFTETwF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[ACTOR:%[0-9]+]], ptr %"\CF\84_0_0", ptr %"\CF\84_0_0.DistributedTargetInvocationDecoder")
// CHECK: [[ARG_0_BUF:%.*]] = alloca %TSi
// CHECK: [[DECODER_REF:%.*]] = load ptr, ptr [[DECODER]]
// CHECK-NEXT: call swiftcc void @"$s27FakeDistributedActorSystems0A17InvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"(ptr noalias sret(%swift.opaque) [[ARG_0_BUF]], ptr @"$sSiN", ptr @"$sSiSesWP", ptr @"$sSiSEsWP", ptr swiftself [[DECODER_REF]], ptr noalias swifterror captures(none) dereferenceable(8) %swifterror)
// CHECK: %._value = getelementptr inbounds{{.*}} %TSi, ptr [[ARG_0_BUF]], i32 0, i32 0
// CHECK-NEXT: [[ARG_VAL:%.*]] = load i64, ptr %._value
// CHECK: call { ptr, ptr } (i32, ptr, ptr, ...) @llvm.coro.suspend.async.sl_p0p0s(
// CHECK-SAME: ptr @"$s27distributed_actor_accessors7MyActorC7simple1yySiYaKFTE",
// CHECK-SAME: ptr {{%[0-9]+}},
// CHECK-SAME: i64 [[ARG_VAL]],
// CHECK-SAME: ptr [[ACTOR]])
// CHECK: call void (ptr, i1, ...) @llvm.coro.end.async(

/// ---> Thunk, accessor and accessor body for `simple2`

// CHECK: define hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7simple2ySSSiYaKFTE"
// CHECK-LABEL: define linkonce_odr hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7simple2ySSSiYaKFTETF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[ARG_TYPES:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[SUBS:%[0-9]+]], ptr [[WITNESS_TABLES:%[0-9]+]], i64 [[NUM_WITNESS_TABLES:%[0-9]+]], ptr [[ACTOR:%[0-9]+]], ptr [[DECODER_TYPE:%[0-9]+]], ptr [[DECODER_PROTOCOL_WITNESS:%[0-9]+]])
// CHECK: call {{.*}} @llvm.coro.suspend.async.sl_p0p0s({{.*}}, ptr @"$s27distributed_actor_accessors7MyActorC7simple2ySSSiYaKFTETwF", ptr {{%[0-9]+}}, ptr [[DECODER]], ptr [[RESULT_BUFF]], ptr [[ACTOR]], ptr [[DECODER_TYPE]], ptr [[DECODER_PROTOCOL_WITNESS]])

/// The `String` result of the thunk is stored into the result buffer

// CHECK-LABEL: define internal swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7simple2ySSSiYaKFTETwF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[ACTOR:%[0-9]+]],
// CHECK: [[NATIVE_ARG_VAL:%.*]] = load i64, ptr %._value
// CHECK: [[THUNK_RESULT:%.*]] = call { ptr, i64, ptr, ptr } (i32, ptr, ptr, ...) @llvm.coro.suspend.async.sl_p0i64p0p0s(
// CHECK-SAME: ptr @"$s27distributed_actor_accessors7MyActorC7simple2ySSSiYaKFTE",
// CHECK-SAME: ptr {{%[0-9]+}},
// CHECK-SAME: i64 [[NATIVE_ARG_VAL]],
// CHECK-SAME: ptr [[ACTOR]])
// CHECK: %._guts = getelementptr inbounds{{.*}} %TSS, ptr [[RESULT_BUFF]], i32 0, i32 0
// CHECK: store i64 {{%[0-9]+}}, ptr %._guts._object._countAndFlagsBits._value
// CHECK: store ptr {{%[0-9]+}}, ptr %._guts._object._object
// CHECK: call void (ptr, i1, ...) @llvm.coro.end.async(

/// ---> Thunk, accessor and accessor body for `simple3`

// CHECK: define hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7simple3ySiSSYaKFTE"
// CHECK-LABEL: define linkonce_odr hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7simple3ySiSSYaKFTETF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[ARG_TYPES:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[SUBS:%[0-9]+]], ptr [[WITNESS_TABLES:%[0-9]+]], i64 [[NUM_WITNESS_TABLES:%[0-9]+]], ptr [[ACTOR:%[0-9]+]], ptr [[DECODER_TYPE:%[0-9]+]], ptr [[DECODER_PROTOCOL_WITNESS:%[0-9]+]])
// CHECK: call {{.*}} @llvm.coro.suspend.async.sl_p0p0s({{.*}}, ptr @"$s27distributed_actor_accessors7MyActorC7simple3ySiSSYaKFTETwF", ptr {{%[0-9]+}}, ptr [[DECODER]], ptr [[RESULT_BUFF]], ptr [[ACTOR]], ptr [[DECODER_TYPE]], ptr [[DECODER_PROTOCOL_WITNESS]])

/// The decoded `String` argument is exploded into its parts for the thunk call,
/// and the `Int` result is stored into the result buffer

// CHECK-LABEL: define internal swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7simple3ySiSSYaKFTETwF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[ACTOR:%[0-9]+]],
// CHECK: call swiftcc void @"$s27FakeDistributedActorSystems0A17InvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"(ptr noalias sret(%swift.opaque) {{%[0-9]+}}, ptr @"$sSSN", ptr @"$sSSSesWP", ptr @"$sSSSEsWP",
// CHECK: [[STR_SIZE:%.*]] = load i64, ptr %._guts._object._countAndFlagsBits._value
// CHECK: [[STR_VAL:%.*]] = load ptr, ptr %._guts._object._object
// CHECK: [[THUNK_RESULT:%.*]] = call { ptr, i64, ptr } (i32, ptr, ptr, ...) @llvm.coro.suspend.async.sl_p0i64p0s(
// CHECK-SAME: ptr @"$s27distributed_actor_accessors7MyActorC7simple3ySiSSYaKFTE",
// CHECK-SAME: ptr {{%[0-9]+}},
// CHECK-SAME: i64 [[STR_SIZE]],
// CHECK-SAME: ptr [[STR_VAL]],
// CHECK-SAME: ptr [[ACTOR]])
// CHECK: [[INT_RES:%.*]] = extractvalue { ptr, i64, ptr } [[THUNK_RESULT]], 1
// CHECK: %._value = getelementptr inbounds{{.*}} %TSi, ptr [[RESULT_BUFF]], i32 0, i32 0
// CHECK: store i64 {{%[0-9]+}}, ptr %._value
// CHECK: call void (ptr, i1, ...) @llvm.coro.end.async(

/// ---> Thunk, accessor and accessor body for `single_case_enum`

// CHECK: define hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC16single_case_enumyAA7SimpleEOAFYaKFTE"
// CHECK-LABEL: define linkonce_odr hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC16single_case_enumyAA7SimpleEOAFYaKFTETF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[ARG_TYPES:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[SUBS:%[0-9]+]], ptr [[WITNESS_TABLES:%[0-9]+]], i64 [[NUM_WITNESS_TABLES:%[0-9]+]], ptr [[ACTOR:%[0-9]+]], ptr [[DECODER_TYPE:%[0-9]+]], ptr [[DECODER_PROTOCOL_WITNESS:%[0-9]+]])
// CHECK: call {{.*}} @llvm.coro.suspend.async.sl_p0p0s({{.*}}, ptr @"$s27distributed_actor_accessors7MyActorC16single_case_enumyAA7SimpleEOAFYaKFTETwF", ptr {{%[0-9]+}}, ptr [[DECODER]], ptr [[RESULT_BUFF]], ptr [[ACTOR]], ptr [[DECODER_TYPE]], ptr [[DECODER_PROTOCOL_WITNESS]])

/// ---> Thunk, accessor and accessor body for `with_indirect_enums`

// CHECK: define hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC19with_indirect_enumsyAA9IndirectEOAF_SitYaKFTE"
// CHECK-LABEL: define linkonce_odr hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC19with_indirect_enumsyAA9IndirectEOAF_SitYaKFTETF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[ARG_TYPES:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[SUBS:%[0-9]+]], ptr [[WITNESS_TABLES:%[0-9]+]], i64 [[NUM_WITNESS_TABLES:%[0-9]+]], ptr [[ACTOR:%[0-9]+]], ptr [[DECODER_TYPE:%[0-9]+]], ptr [[DECODER_PROTOCOL_WITNESS:%[0-9]+]])
// CHECK: call {{.*}} @llvm.coro.suspend.async.sl_p0p0s({{.*}}, ptr @"$s27distributed_actor_accessors7MyActorC19with_indirect_enumsyAA9IndirectEOAF_SitYaKFTETwF", ptr {{%[0-9]+}}, ptr [[DECODER]], ptr [[RESULT_BUFF]], ptr [[ACTOR]], ptr [[DECODER_TYPE]], ptr [[DECODER_PROTOCOL_WITNESS]])

/// Both arguments are decoded, then passed to the thunk

// CHECK-LABEL: define internal swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC19with_indirect_enumsyAA9IndirectEOAF_SitYaKFTETwF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[ACTOR:%[0-9]+]],
// CHECK: call swiftcc void @"$s27FakeDistributedActorSystems0A17InvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"(ptr noalias sret(%swift.opaque) [[ARG_0_BUF:%[0-9]+]], ptr {{.*}}@"$s27distributed_actor_accessors9IndirectEOMf"
// CHECK: call swiftcc void @"$s27FakeDistributedActorSystems0A17InvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"(ptr noalias sret(%swift.opaque) [[ARG_1_BUF:%[0-9]+]], ptr @"$sSiN", ptr @"$sSiSesWP", ptr @"$sSiSEsWP",
// CHECK: [[NATIVE_ENUM_VAL:%.*]] = load ptr, ptr [[ARG_0_BUF]]
// CHECK: %._value = getelementptr inbounds{{.*}} %TSi, ptr [[ARG_1_BUF]], i32 0, i32 0
// CHECK-NEXT: [[NATIVE_INT_VAL:%.*]] = load i64, ptr %._value
// CHECK: [[THUNK_RESULT:%.*]] = call { ptr, ptr, ptr } (i32, ptr, ptr, ...) @llvm.coro.suspend.async.sl_p0p0p0s({{.*}}, ptr {{.*}}, ptr [[NATIVE_ENUM_VAL]], i64 [[NATIVE_INT_VAL]], ptr [[ACTOR]])
// CHECK: store ptr {{%[0-9]+}}, ptr [[RESULT_BUFF]]
// CHECK: call void (ptr, i1, ...) @llvm.coro.end.async(

/// ---> Thunk, accessor and accessor body for `complex`

// CHECK: define hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7complexyAA11LargeStructVSaySiG_AA3ObjCSSSgAFtYaKFTE"
// CHECK-LABEL: define linkonce_odr hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7complexyAA11LargeStructVSaySiG_AA3ObjCSSSgAFtYaKFTETF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[ARG_TYPES:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[SUBS:%[0-9]+]], ptr [[WITNESS_TABLES:%[0-9]+]], i64 [[NUM_WITNESS_TABLES:%[0-9]+]], ptr [[ACTOR:%[0-9]+]], ptr [[DECODER_TYPE:%[0-9]+]], ptr [[DECODER_PROTOCOL_WITNESS:%[0-9]+]])
// CHECK: call {{.*}} @llvm.coro.suspend.async.sl_p0p0s({{.*}}, ptr @"$s27distributed_actor_accessors7MyActorC7complexyAA11LargeStructVSaySiG_AA3ObjCSSSgAFtYaKFTETwF", ptr {{%[0-9]+}}, ptr [[DECODER]], ptr [[RESULT_BUFF]], ptr [[ACTOR]], ptr [[DECODER_TYPE]], ptr [[DECODER_PROTOCOL_WITNESS]])

/// All four arguments are decoded; `LargeStruct` is passed indirectly, and so
/// is the result, which is copied into the result buffer

// CHECK-LABEL: define internal swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC7complexyAA11LargeStructVSaySiG_AA3ObjCSSSgAFtYaKFTETwF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[ACTOR:%[0-9]+]],
// CHECK: call swiftcc void @"$s27FakeDistributedActorSystems0A17InvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"(
// CHECK: call swiftcc void @"$s27FakeDistributedActorSystems0A17InvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"(
// CHECK: call swiftcc void @"$s27FakeDistributedActorSystems0A17InvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"(
// CHECK: call swiftcc void @"$s27FakeDistributedActorSystems0A17InvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"(ptr noalias sret(%swift.opaque) {{%[0-9]+}}, ptr {{.*}}@"$s27distributed_actor_accessors11LargeStructVMf"
// CHECK: [[NATIVE_ARR_VAL:%.*]] = load ptr, ptr %._buffer._storage.rawValue
// CHECK: call { ptr, ptr } (i32, ptr, ptr, ...) @llvm.coro.suspend.async.sl_p0p0s({{.*}}, ptr @"$s27distributed_actor_accessors7MyActorC7complexyAA11LargeStructVSaySiG_AA3ObjCSSSgAFtYaKFTE", ptr [[INDIRECT_RESULT:%[0-9]+]], ptr {{%[0-9]+}}, ptr [[NATIVE_ARR_VAL]], ptr {{%[0-9]+}}, i64 {{%[0-9]+}}, ptr {{%[0-9]+}}, ptr {{%[0-9]+}}, ptr [[ACTOR]])
// CHECK: call void @llvm.memcpy.p0.p0.i64(ptr align 8 [[RESULT_BUFF]], ptr align 8 [[INDIRECT_RESULT]], i64 40, i1 false)
// CHECK: call void (ptr, i1, ...) @llvm.coro.end.async(

/// ---> Accessor body for `genericArgs`, the generic parameters of the target
/// and their conformances are passed by the accessor

// CHECK-LABEL: define internal swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC11genericArgsyyx_Sayq_GtYaKSeRzSERzSeR_SER_r0_lFTETwF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[ACTOR:%[0-9]+]], ptr %"\CF\84_0_0", ptr %"\CF\84_0_1", ptr %"\CF\84_1_0", ptr %"\CF\84_0_0.Decodable", ptr %"\CF\84_0_0.Encodable", ptr %"\CF\84_0_1.Decodable", ptr %"\CF\84_0_1.Encodable", ptr %"\CF\84_1_0.DistributedTargetInvocationDecoder")

/// ---> Decode `T`, using the bound generic argument

// CHECK: call swiftcc void @"$s27FakeDistributedActorSystems0A17InvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"(ptr noalias sret(%swift.opaque) [[ARG_0_BUF:%[0-9]+]], ptr %"\CF\84_0_0", ptr %"\CF\84_0_0.Decodable", ptr %"\CF\84_0_0.Encodable",

/// ---> Decode `[U]`

// CHECK: call swiftcc void @"$s27FakeDistributedActorSystems0A17InvocationDecoderC18decodeNextArgumentxyKSeRzSERzlF"(
// CHECK: [[TYPED_ARG_1:%.*]] = load ptr, ptr %._buffer._storage.rawValue

/// ---> Check that distributed thunk call is formed correctly

// CHECK: call { ptr, ptr } (i32, ptr, ptr, ...) @llvm.coro.suspend.async.sl_p0p0s({{.*}}, ptr @"$s27distributed_actor_accessors7MyActorC11genericArgsyyx_Sayq_GtYaKSeRzSERzSeR_SER_r0_lFTE", ptr {{%[0-9]+}}, ptr [[ARG_0_BUF]], ptr [[TYPED_ARG_1]], ptr %"\CF\84_0_0", ptr %"\CF\84_0_1", ptr %"\CF\84_0_0.Decodable", ptr %"\CF\84_0_0.Encodable", ptr %"\CF\84_0_1.Decodable", ptr %"\CF\84_0_1.Encodable", ptr [[ACTOR]])

/// ---> Accessor body for `MyOtherActor.empty`

/// Let's check that there is no argument decoding since parameter list is empty

// CHECK-LABEL: define internal swift{{(tail)?}}cc void @"$s27distributed_actor_accessors12MyOtherActorC5emptyyyYaKFTETwF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias {{%[0-9]+}}, ptr {{%[0-9]+}}, ptr [[ACTOR:%[0-9]+]],
// CHECK-NOT: decodeNextArgument
// CHECK: call { ptr, ptr } (i32, ptr, ptr, ...) @llvm.coro.suspend.async.sl_p0p0s({{.*}}, ptr @"$s27distributed_actor_accessors12MyOtherActorC5emptyyyYaKFTE", ptr {{%[0-9]+}}, ptr [[ACTOR]])

/// ---> Accessor for `genericArgs`

// CHECK-LABEL: define linkonce_odr hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors7MyActorC11genericArgsyyx_Sayq_GtYaKSeRzSERzSeR_SER_r0_lFTETF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[ARG_TYPES:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[SUBS:%[0-9]+]], ptr [[WITNESS_TABLES:%[0-9]+]], i64 [[NUM_WITNESS_TABLES:%[0-9]+]], ptr [[ACTOR:%[0-9]+]], ptr [[DECODER_TYPE:%[0-9]+]], ptr [[DECODER_PROTOCOL_WITNESS:%[0-9]+]])

/// First, check whether the number of witness tables matches expected

// CHECK: [[IS_INCORRECT_WITNESSES:%.*]] = icmp ne i64 [[NUM_WITNESS_TABLES]], 4
// CHECK-NEXT: br i1 [[IS_INCORRECT_WITNESSES]], label %incorrect-witness-tables, label [[LOAD_WITNESS_TABLES:%.*]]
// CHECK: incorrect-witness-tables:
// CHECK-NEXT: unreachable

/// ---> Load generic argument substitutions from the caller-provided buffer

// CHECK: [[SUB_T_ADDR:%.*]] = getelementptr inbounds ptr, ptr [[SUBS]], i64 0
// CHECK-NEXT: [[SUB_T:%.*]] = load ptr, ptr [[SUB_T_ADDR]]
// CHECK-NEXT: [[SUB_U_ADDR:%.*]] = getelementptr inbounds ptr, ptr [[SUBS]], i64 1
// CHECK-NEXT: [[SUB_U:%.*]] = load ptr, ptr [[SUB_U_ADDR]]

/// --> Load witness tables from caller-provided buffer

// CHECK: [[T_DECODABLE_ADDR:%.*]] = getelementptr inbounds ptr, ptr [[WITNESS_TABLES]], i64 0
// CHECK-NEXT: [[T_DECODABLE:%.*]] = load ptr, ptr [[T_DECODABLE_ADDR]]
// CHECK-NEXT: [[T_ENCODABLE_ADDR:%.*]] = getelementptr inbounds ptr, ptr [[WITNESS_TABLES]], i64 1
// CHECK-NEXT: [[T_ENCODABLE:%.*]] = load ptr, ptr [[T_ENCODABLE_ADDR]]
// CHECK-NEXT: [[U_DECODABLE_ADDR:%.*]] = getelementptr inbounds ptr, ptr [[WITNESS_TABLES]], i64 2
// CHECK-NEXT: [[U_DECODABLE:%.*]] = load ptr, ptr [[U_DECODABLE_ADDR]]
// CHECK-NEXT: [[U_ENCODABLE_ADDR:%.*]] = getelementptr inbounds ptr, ptr [[WITNESS_TABLES]], i64 3
// CHECK-NEXT: [[U_ENCODABLE:%.*]] = load ptr, ptr [[U_ENCODABLE_ADDR]]

/// ---> Call the accessor body with the generic arguments bound

// CHECK: call {{.*}} @llvm.coro.suspend.async.sl_p0p0s({{.*}}, ptr @"$s27distributed_actor_accessors7MyActorC11genericArgsyyx_Sayq_GtYaKSeRzSERzSeR_SER_r0_lFTETwF", ptr {{%[0-9]+}}, ptr [[DECODER]], ptr [[RESULT_BUFF]], ptr [[ACTOR]], ptr [[SUB_T]], ptr [[SUB_U]], ptr [[DECODER_TYPE]], ptr [[T_DECODABLE]], ptr [[T_ENCODABLE]], ptr [[U_DECODABLE]], ptr [[U_ENCODABLE]], ptr [[DECODER_PROTOCOL_WITNESS]])

/// ---> Accessor for `MyOtherActor.empty`

// CHECK-LABEL: define linkonce_odr hidden swift{{(tail)?}}cc void @"$s27distributed_actor_accessors12MyOtherActorC5emptyyyYaKFTETF"
// CHECK-SAME: (ptr swiftasync %0, ptr noalias [[DECODER:%[0-9]+]], ptr [[ARG_TYPES:%[0-9]+]], ptr [[RESULT_BUFF:%[0-9]+]], ptr [[SUBS:%[0-9]+]], ptr [[WITNESS_TABLES:%[0-9]+]], i64 [[NUM_WITNESS_TABLES:%[0-9]+]], ptr [[ACTOR:%[0-9]+]], ptr [[DECODER_TYPE:%[0-9]+]], ptr [[DECODER_PROTOCOL_WITNESS:%[0-9]+]])
// CHECK-NEXT: entry:
// CHECK-NOT: decodeNextArgument
// CHECK: call {{.*}} @llvm.coro.suspend.async.sl_p0p0s({{.*}}, ptr @"$s27distributed_actor_accessors12MyOtherActorC5emptyyyYaKFTETwF", ptr {{%[0-9]+}}, ptr [[DECODER]], ptr [[RESULT_BUFF]], ptr [[ACTOR]], ptr [[DECODER_TYPE]], ptr [[DECODER_PROTOCOL_WITNESS]])

/// A loadable `sending` (+1) parameter used to crash IRGen with an invalid
/// bitcast in the accessor.

final class SendingRef: Codable, @unchecked Sendable {
  init() {}
  required init(from decoder: Decoder) throws { fatalError() }
  func encode(to encoder: Encoder) throws {}
}

distributed actor SendingActor {
  distributed func owned(_ a: sending SendingRef, _ b: SendingRef) -> Int { 1 }
}

// CHECK-LABEL: define{{.*}} @"$s27distributed_actor_accessors12SendingActorC5owned{{.*}}TETF"
