//===--- RuntimeFunctions.cpp - Runtime function database checks ----------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2027 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// IRGen declares and calls runtime functions based on RuntimeFunctions.def, and
// never sees their C++ declarations. Check at compile time that the calling
// convention, the number of arguments and whether there is a result match them.
// The types are not compared.
//
//===----------------------------------------------------------------------===//

#include "runtime/AutoDiffSupport.h"
#include "runtime/BytecodeLayouts.h"
#include "swift/ABI/Metadata.h"
#include "swift/Runtime/Borrow.h"
#include "swift/Runtime/Casting.h"
#include "swift/Runtime/Concurrency.h"
#include "swift/Runtime/CustomRRABI.h"
#include "swift/Runtime/Enum.h"
#include "swift/Runtime/Error.h"
#include "swift/Runtime/Exception.h"
#include "swift/Runtime/Exclusivity.h"
#include "swift/Runtime/FunctionReplacement.h"
#include "swift/Runtime/Heap.h"
#include "swift/Runtime/HeapObject.h"
#include "swift/Runtime/Metadata.h"
#include "swift/Runtime/Numeric.h"
#include "swift/Runtime/Once.h"

#include <string_view>
#include <type_traits>

using namespace swift;

namespace {

// Targets without swiftasynccall fall back to swiftcall, like IRGen does.
#if __has_feature(swiftasynccc) || __has_extension(swiftasynccc)
#define HAS_SWIFTASYNCCC 1
#else
#define HAS_SWIFTASYNCCC 0
#endif

enum CallingConv {
  C_CC,
  SwiftCC,
#if HAS_SWIFTASYNCCC
  SwiftAsyncCC,
#else
  SwiftAsyncCC = SwiftCC,
#endif
};

/// The number of LLVM arguments that a C++ parameter is passed as.
template <class T>
constexpr int numArgs = 1;
template <>
constexpr int numArgs<SerialExecutorRef> = 2;
template <>
constexpr int numArgs<IntegerLiteral> = 2;

template <class T>
struct FunctionInfo;

#define FUNCTION_INFO(CC, ATTRS)                                               \
  template <class R, class... Params>                                          \
  struct FunctionInfo<ATTRS R(Params...)> {                                    \
    static constexpr CallingConv callingConv = CC;                             \
    static constexpr int argCount = (0 + ... + numArgs<Params>);               \
    static constexpr bool returnsVoid = std::is_void_v<R>;                     \
  };
FUNCTION_INFO(C_CC, )
FUNCTION_INFO(C_CC, __attribute__((noreturn)))
FUNCTION_INFO(SwiftCC, SWIFT_CC(swift))
FUNCTION_INFO(SwiftCC, SWIFT_CC(swift) __attribute__((noreturn)))
#if HAS_SWIFTASYNCCC
FUNCTION_INFO(SwiftAsyncCC, SWIFT_CC(swiftasync))
#endif
#undef FUNCTION_INFO

// UNCHECKED_<name> excludes a function from the checks.

// The parameters have special ABI attributes like `swift_context`, which
// FunctionInfo doesn't match.
#define UNCHECKED_swift_willThrow ~, SKIP
#define UNCHECKED_swift_task_switch ~, SKIP
#define UNCHECKED_swift_asyncLet_finish ~, SKIP

// FIXME: Builtin.unexpectedError passes only the error, but the function takes
// five arguments.
#define UNCHECKED_swift_unexpectedError ~, SKIP

// FIXME: The actual name has a `swift_task_` prefix. With the right name, the SIL
// linker finds the function in embedded Swift, but requires it to be public.
#define UNCHECKED_deinitOnExecutorMainActorBackDeploy ~, SKIP

// These use a custom calling convention and have no C++ declaration.
#define UNCHECKED_swift_bridgeObjectReleaseDirect ~, SKIP
#define UNCHECKED_swift_bridgeObjectRetainDirect ~, SKIP
#define UNCHECKED_swift_releaseDirect ~, SKIP
#define UNCHECKED_swift_retainDirect ~, SKIP

// These are only declared with Objective-C interop.
#if !SWIFT_OBJC_INTEROP
#define UNCHECKED_swift_dynamicCastObjCClass ~, SKIP
#define UNCHECKED_swift_dynamicCastObjCClassMetatype ~, SKIP
#define UNCHECKED_swift_dynamicCastObjCClassMetatypeUnconditional ~, SKIP
#define UNCHECKED_swift_dynamicCastObjCClassUnconditional ~, SKIP
#define UNCHECKED_swift_getInitializedObjCClass ~, SKIP
#define UNCHECKED_swift_getObjCClassFromMetadata ~, SKIP
#define UNCHECKED_swift_getObjCClassFromObject ~, SKIP
#define UNCHECKED_swift_getObjCClassMetadata ~, SKIP
#define UNCHECKED_swift_getObjCMetatypeFromMetadata ~, SKIP
#define UNCHECKED_swift_instantiateObjCClass ~, SKIP
#define UNCHECKED_swift_updateClassMetadata ~, SKIP
#define UNCHECKED_swift_updateClassMetadata2 ~, SKIP
#define UNCHECKED_swift_updatePureObjCClassMetadata ~, SKIP
#endif

// FIXME: The headers above don't declare these in this configuration. Don't add
// new functions here, declare them in a header instead.
#define UNCHECKED__swift_debug_verifyTypeLayoutAttribute ~, SKIP
#define UNCHECKED_swift_allocBoxTyped ~, SKIP
#define UNCHECKED_swift_allocObjectTyped ~, SKIP
#define UNCHECKED_swift_allocRawTyped ~, SKIP
#define UNCHECKED_swift_arrayAssignWithCopyBackToFront ~, SKIP
#define UNCHECKED_swift_arrayAssignWithCopyFrontToBack ~, SKIP
#define UNCHECKED_swift_arrayAssignWithCopyNoAlias ~, SKIP
#define UNCHECKED_swift_arrayAssignWithTake ~, SKIP
#define UNCHECKED_swift_arrayDestroy ~, SKIP
#define UNCHECKED_swift_arrayInitWithCopy ~, SKIP
#define UNCHECKED_swift_arrayInitWithTakeBackToFront ~, SKIP
#define UNCHECKED_swift_arrayInitWithTakeFrontToBack ~, SKIP
#define UNCHECKED_swift_arrayInitWithTakeNoAlias ~, SKIP
#define UNCHECKED_swift_coroFrameAllocTyped ~, SKIP
#define UNCHECKED_swift_coroFrameDeallocTyped ~, SKIP
#define UNCHECKED_swift_deallocClassInstanceTyped ~, SKIP
#define UNCHECKED_swift_deallocObjectTyped ~, SKIP
#define UNCHECKED_swift_deallocPartialClassInstanceTyped ~, SKIP
#define UNCHECKED_swift_deallocRawTyped ~, SKIP
#define UNCHECKED_swift_deallocUninitializedObjectTyped ~, SKIP
#define UNCHECKED_swift_deletedAsyncMethodError ~, SKIP
#define UNCHECKED_swift_deletedMethodError ~, SKIP
#define UNCHECKED_swift_distributedActor_remote_initialize_embedded ~, SKIP
#define UNCHECKED_swift_dynamicCastMetatypeToObjectConditional ~, SKIP
#define UNCHECKED_swift_dynamicCastMetatypeToObjectUnconditional ~, SKIP
#define UNCHECKED_swift_dynamicCastObjCProtocolConditional ~, SKIP
#define UNCHECKED_swift_dynamicCastObjCProtocolUnconditional ~, SKIP
#define UNCHECKED_swift_dynamicCastTypeToObjCProtocolConditional ~, SKIP
#define UNCHECKED_swift_dynamicCastTypeToObjCProtocolUnconditional ~, SKIP
#define UNCHECKED_swift_getFunctionTypeMetadataGlobalActorBackDeploy ~, SKIP
#define UNCHECKED_swift_getOpaqueTypeConformance ~, SKIP
#define UNCHECKED_swift_getOpaqueTypeConformance2 ~, SKIP
#define UNCHECKED_swift_getOpaqueTypeMetadata ~, SKIP
#define UNCHECKED_swift_getOpaqueTypeMetadata2 ~, SKIP
#define UNCHECKED_swift_getTypeByMangledNameInContext ~, SKIP
#define UNCHECKED_swift_getTypeByMangledNameInContext2 ~, SKIP
#define UNCHECKED_swift_getTypeByMangledNameInContextInMetadataState ~, SKIP
#define UNCHECKED_swift_getTypeByMangledNameInContextInMetadataState2 ~, SKIP
#define UNCHECKED_swift_isClassType ~, SKIP
#define UNCHECKED_swift_isOptionalType ~, SKIP
#define UNCHECKED_swift_makeBoxUniqueTyped ~, SKIP
#define UNCHECKED_swift_objc_swift3ImplicitObjCEntrypoint ~, SKIP
#define UNCHECKED_swift_onceClosureDestroyedError ~, SKIP
#define UNCHECKED_swift_releaseBox ~, SKIP
#define UNCHECKED_swift_releaseBoxTyped ~, SKIP
#define UNCHECKED_swift_task_run_inline ~, SKIP

#define SELECT_SECOND(...) SELECT_SECOND_(__VA_ARGS__)
#define SELECT_SECOND_(FIRST, SECOND, ...) SECOND
#define CONCAT(A, B) CONCAT_(A, B)
#define CONCAT_(A, B) A##B

#define ARGS(...)                                                              \
  (sizeof(#__VA_ARGS__) == 1                                                   \
       ? 0                                                                     \
       : COUNT_ARGS(__VA_ARGS__, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1, ))
#define COUNT_ARGS(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, N, ...) N
#define NO_ARGS 0
#define RETURNS(...)                                                           \
  (sizeof(#__VA_ARGS__) == 1 || std::string_view(#__VA_ARGS__) == "VoidTy")

#define CHECK_IMPL(NAME, CC, ARG_COUNT, RETURNS_VOID)                          \
  static_assert(FunctionInfo<decltype(NAME)>::callingConv == CC,               \
                #NAME ": calling convention differs from its declaration");    \
  static_assert(FunctionInfo<decltype(NAME)>::argCount == ARG_COUNT,           \
                #NAME ": argument count differs from its declaration");        \
  static_assert(FunctionInfo<decltype(NAME)>::returnsVoid == RETURNS_VOID,     \
                #NAME ": void result differs from its declaration");
#define CHECK_SKIP(NAME, CC, ARG_COUNT, RETURNS_VOID)

// Only check functions that are defined by the Swift runtime.
#define CHECK_Swift(NAME, CC, ARG_COUNT, RETURNS_VOID)                         \
  CONCAT(CHECK_, SELECT_SECOND(UNCHECKED_##NAME, IMPL, ))                      \
  (NAME, CC, ARG_COUNT, RETURNS_VOID)
#define CHECK__Concurrency CHECK_Swift
#define CHECK_BlocksRuntime CHECK_SKIP
#define CHECK_c CHECK_SKIP
#define CHECK_libgcc CHECK_SKIP
#define CHECK_objc2 CHECK_SKIP
#define CHECK_tsan CHECK_SKIP

#define FUNCTION(ID, MODULE, NAME, CC, AVAILABILITY, RETURNS_VOID, ARG_COUNT,  \
                 ATTRS, EFFECT, MEMEFFECTS)                                    \
  CHECK_##MODULE(NAME, CC, ARG_COUNT, RETURNS_VOID)
#include "swift/Runtime/RuntimeFunctions.def"

} // end anonymous namespace
