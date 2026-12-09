# We can't currently build the runtime tests under ASAN
# The problem is that we want to use the just\build compiler (just like the
# runtime) but ASAN will complain if we link against libgtest and LLVMSupport
# libraries because they were compiled with the host compiler.
if(("${SWIFT_HOST_VARIANT_SDK}" STREQUAL "${SWIFT_PRIMARY_VARIANT_SDK}") AND
  ("${SWIFT_HOST_VARIANT_ARCH}" STREQUAL "${SWIFT_PRIMARY_VARIANT_ARCH}") AND
  (NOT (LLVM_USE_SANITIZER STREQUAL "Address")))

  if("${CMAKE_C_COMPILER_ID}" MATCHES "Clang")
    if(NOT SWIFT_BUILD_RUNTIME_WITH_HOST_COMPILER)
      if(SWIFT_COMPILER_IS_MSVC_LIKE)
        set(CMAKE_CXX_COMPILER "${SWIFT_NATIVE_CLANG_TOOLS_PATH}/clang-cl")
        set(CMAKE_C_COMPILER "${SWIFT_NATIVE_CLANG_TOOLS_PATH}/clang-cl")
      else()
        set(CMAKE_CXX_COMPILER "${SWIFT_NATIVE_CLANG_TOOLS_PATH}/clang++")
        set(CMAKE_C_COMPILER "${SWIFT_NATIVE_CLANG_TOOLS_PATH}/clang")
      endif()
    endif()
  elseif(SWIFT_BUILD_RUNTIME_WITH_HOST_COMPILER)
    message(FATAL_ERROR "Building the swift runtime is not supported with ${CMAKE_C_COMPILER_ID}. Use the just-built clang instead.")
  else()
    message(WARNING "Building the swift runtime using the host compiler, and not the just-built clang.")

    # If we use Clang-cl or MSVC, CMake provides default compiler and linker flags that are incompatible
    # with the frontend of Clang or Clang++.
    if(SWIFT_COMPILER_IS_MSVC_LIKE)
      set(CMAKE_CXX_COMPILER "${SWIFT_NATIVE_CLANG_TOOLS_PATH}/clang-cl")
      set(CMAKE_C_COMPILER "${SWIFT_NATIVE_CLANG_TOOLS_PATH}/clang-cl")
    else()
      set(CMAKE_CXX_COMPILER "${SWIFT_NATIVE_CLANG_TOOLS_PATH}/clang++")
      set(CMAKE_C_COMPILER "${SWIFT_NATIVE_CLANG_TOOLS_PATH}/clang")
    endif()

    if(CMAKE_C_COMPILER_LAUNCHER MATCHES ".*distcc")
      set(CMAKE_C_COMPILER_LAUNCHER "")
    endif()
    if(CMAKE_CXX_COMPILER_LAUNCHER MATCHES ".*distcc")
      set(CMAKE_CXX_COMPILER_LAUNCHER "")
    endif()
  endif()

  add_subdirectory(LongTests)

  set(PLATFORM_SOURCES)
  set(RUNTIME_OBJC_TEST_SOURCES)
  set(RUNTIME_OBJC_TEST_OBJECTS)
  set(PLATFORM_TARGET_LINK_LIBRARIES)
  if(SWIFT_HOST_VARIANT MATCHES "${SWIFT_DARWIN_VARIANTS}")
    find_library(FOUNDATION_LIBRARY Foundation)
    list(APPEND PLATFORM_SOURCES
      weak.mm
      Refcounting.mm
      )

    # The tests need the internal (non-exported) ObjC parts of the runtime, but
    # these define ObjC classes that would clash with the ones in libswiftCore.
    # So we compile our own copy of them, with the classes renamed.
    set(RUNTIME_OBJC_TEST_SOURCES
      ${SWIFT_SOURCE_DIR}/stdlib/public/runtime/ErrorObject.mm
      ${SWIFT_SOURCE_DIR}/stdlib/public/runtime/SwiftObject.mm
      ${SWIFT_SOURCE_DIR}/stdlib/public/runtime/SwiftValue.mm
      ${SWIFT_SOURCE_DIR}/stdlib/public/runtime/ReflectionMirrorObjC.mm
      ${SWIFT_SOURCE_DIR}/stdlib/public/runtime/ObjCRuntimeGetImageNameFromClass.mm)
    set_source_files_properties(${RUNTIME_OBJC_TEST_SOURCES} PROPERTIES
      COMPILE_DEFINITIONS
        "SWIFT_RUNTIME_TESTS_RENAME_OBJC_CLASSES;SWIFT_TARGET_LIBRARY_NAME=swiftRuntimeCore;__SwiftNSErrorLayoutStandin=__SwiftNSErrorLayoutStandinForTests;__SwiftNativeNSError=__SwiftNativeNSErrorForTests")
    # We need to link swiftCore on Darwin because the runtime still relies on
    # some stdlib hooks to implement SwiftObject.
    list(APPEND PLATFORM_TARGET_LINK_LIBRARIES
      ${FOUNDATION_LIBRARY}
      swift_Concurrency${SWIFT_PRIMARY_VARIANT_SUFFIX}
      swiftStdlibUnittest${SWIFT_PRIMARY_VARIANT_SUFFIX}
      )
  elseif(SWIFT_HOST_VARIANT STREQUAL "Linux")
    if(SWIFT_HOST_VARIANT_ARCH MATCHES "armv6|armv7|i686")
      list(APPEND PLATFORM_TARGET_LINK_LIBRARIES
        "atomic")
    endif()
  elseif(SWIFT_HOST_VARIANT STREQUAL "freebsd")
    find_library(EXECINFO_LIBRARY execinfo)
    list(APPEND PLATFORM_TARGET_LINK_LIBRARIES
      ${EXECINFO_LIBRARY}
      )
  elseif(SWIFT_HOST_VARIANT STREQUAL "windows")
    list(APPEND PLATFORM_TARGET_LINK_LIBRARIES DbgHelp;Synchronization)
  endif()

  if(SWIFT_ENABLE_EXPERIMENTAL_CONCURRENCY)
    list(APPEND PLATFORM_SOURCES
      Actor.cpp
      TaskStatus.cpp
      )
    list(APPEND PLATFORM_TARGET_LINK_LIBRARIES
      swift_Concurrency${SWIFT_PRIMARY_VARIANT_SUFFIX}
      )

    if(NOT "${SWIFT_PRIMARY_VARIANT_SDK}" IN_LIST SWIFT_DARWIN_PLATFORMS)
      list(APPEND PLATFORM_TARGET_LINK_LIBRARIES
        dispatch${SWIFT_PRIMARY_VARIANT_SUFFIX}
        BlocksRuntime${SWIFT_PRIMARY_VARIANT_SUFFIX}
        )
    endif()
  endif()

  if(SWIFT_ENABLE_EXPERIMENTAL_DISTRIBUTED)
#    list(APPEND PLATFORM_SOURCES
#      DistributedActor.cpp
#      )
    list(APPEND PLATFORM_TARGET_LINK_LIBRARIES
      swiftDistributed${SWIFT_PRIMARY_VARIANT_SUFFIX}
      )
  endif()

  # Don't complain about these files not being in the sources list.
  set(LLVM_OPTIONAL_SOURCES
    weak.mm
    Refcounting.mm
    Actor.cpp
    TaskStatus.cpp)

  # On non-Darwin platforms there are no ObjC classes to clash, so just use the
  # objects from the runtime build.
  if(NOT RUNTIME_OBJC_TEST_SOURCES)
    set(RUNTIME_OBJC_TEST_OBJECTS
      $<TARGET_OBJECTS:swiftRuntimeCoreObjC${SWIFT_PRIMARY_VARIANT_SUFFIX}>)
  endif()

  # The reusable LLVMSupport PCH is the host's, built without
  # SWIFT_INLINE_NAMESPACE, so its `::llvm` clashes with the runtime's own
  # namespaced copy this target uses (see SWIFT_INLINE_NAMESPACE=__runtime
  # below). Disable reuse rather than build against the wrong namespace.
  add_swift_unittest(SwiftRuntimeTests IS_TARGET_TEST DISABLE_PCH_REUSE
    Array.cpp
    CompatibilityOverrideRuntime.cpp
    CompatibilityOverrideConcurrency.cpp
    Concurrent.cpp
    COMDynamicCast.cpp
    COMMetadata.cpp
    COMSwiftObject.cpp
    CrashReporter.cpp
    Metadata.cpp
    Enum.cpp
    ExtendedExistential.cpp
    Heap.cpp
    InstancePrefix.cpp
    PrebuiltStringMap.cpp
    Refcounting.cpp
    Stdlib.cpp
    StackAllocator.cpp
    TypeLayoutChecks.cpp
    ${PLATFORM_SOURCES}
    ${RUNTIME_OBJC_TEST_SOURCES}

    # The runtime tests link to internal runtime symbols, which aren't exported
    # from the swiftCore dylib, so we need to link to both the runtime archive
    # and the stdlib.  The ObjC parts of the runtime (swiftRuntimeCoreObjC) are
    # deliberately not included; see RUNTIME_OBJC_TEST_SOURCES above.
    $<TARGET_OBJECTS:swiftRuntimeCore${SWIFT_PRIMARY_VARIANT_SUFFIX}>
    ${RUNTIME_OBJC_TEST_OBJECTS}
    $<TARGET_OBJECTS:swiftLLVMSupport${SWIFT_PRIMARY_VARIANT_SUFFIX}>
    $<TARGET_OBJECTS:swiftDemangling${SWIFT_PRIMARY_VARIANT_SUFFIX}>
    )

  # The local stdlib implementation provides definitions of the swiftCore
  # interfaces to avoid pulling in swiftCore itself.  Build the SwiftRuntimeTests
  # with swiftCore_EXPORTS to permit exporting the stdlib interfaces.
  target_compile_definitions(SwiftRuntimeTests
                             PRIVATE
                               swiftCore_EXPORTS
                               SWIFT_INLINE_NAMESPACE=__runtime
                               $<$<BOOL:${SWIFT_STDLIB_ASSERTIONS}>:SWIFT_RUNTIME_TESTS_ENABLE_ASSERTIONS>)

  if(SWIFT_STDLIB_SUPPORT_BACK_DEPLOYMENT)
    target_compile_definitions(SwiftRuntimeTests
                               PRIVATE SWIFT_STDLIB_SUPPORT_BACK_DEPLOYMENT)
  endif()

  target_include_directories(SwiftRuntimeTests BEFORE PRIVATE
    ${SWIFT_SOURCE_DIR}/stdlib/include)
  target_include_directories(SwiftRuntimeTests BEFORE PRIVATE
    ${SWIFT_SOURCE_DIR}/stdlib/public)
  target_include_directories(SwiftRuntimeTests BEFORE PRIVATE
    ${SWIFT_SOURCE_DIR}/stdlib/public/EmbeddedPlatform/include)

  # `stdlib/include/llvm/Support` headers, a subset of
  # `llvm-project/llvm/include/llvm/Support`, are not compatible with the
  # latter.
  #
  # Since we favor stdlib headers here, this makes sure Support headers will not
  # be transitively included through gtest, and helps to avoid mixed includes,
  # where a Support header existing only in LLVM is picked from LLVM, whereas
  # a Support header existing in both of the aforementioned directories is
  # picked from our stdlib.
  target_compile_definitions(SwiftRuntimeTests PRIVATE
    GTEST_NO_LLVM_SUPPORT)

  # FIXME: cross-compile for all variants.
  target_link_libraries(SwiftRuntimeTests
    PRIVATE
    swiftCore${SWIFT_PRIMARY_VARIANT_SUFFIX}
    swiftThreading${SWIFT_PRIMARY_VARIANT_SUFFIX}
    ${PLATFORM_TARGET_LINK_LIBRARIES}
    )

###
# GTEST_SKIP conditions.
#
# Sometimes, we need to skip running a unit test due to some bug on a specific
# platform. You can add a skip like this to the test:
#
#  #ifdef __SKIP_RDAR123__
#    GTEST_SKIP() << "Skipping due to rdar://123";
#  #endif
#
# and use CMake to detect the OS, such as via
#  
#  if(EXISTS "/etc/os-release")
#    file(READ "/etc/os-release" OS_RELEASE)
#     if(OS_RELEASE MATCHES "Amazon Linux 2")
#       ...
#
# and use 
#   
#    target_compile_definitions(SwiftRuntimeTests PRIVATE __SKIP_RDAR123__)
#
# to add the preprocessor definition.


# A few unit tests with actor scheduling are failing AL2 aarch64 (rdar://163604876)
if(EXISTS "/etc/os-release")
    file(READ "/etc/os-release" OS_RELEASE)
    if(OS_RELEASE MATCHES "Amazon Linux 2" AND CMAKE_SYSTEM_PROCESSOR MATCHES "aarch64|ARM64|arm64")
        target_compile_definitions(SwiftRuntimeTests PRIVATE __SKIP_RDAR163604876__)
    endif()
endif()

endif()
