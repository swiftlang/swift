# The executors of the platforms other than the Apple platforms, such as the
# `pthread` and Win32 executors.
#
# Resync.cmake copies the sources from the `PlatformExecutors` and
# `CPlatformExecutors` targets of the swift-platform-executors checkout. The
# sources guard the code of each platform with `#if`, so all of them are built
# on every platform, except for the Dispatch executors, which are only for the
# Apple platforms.

# The package's C shim `CPlatformExecutors` is built here as the module
# `_PlatformExecutorsCShims`, so that it doesn't clash with the package's own
# module when the package is built with this toolchain. The package's sources
# import and qualify names with `CPlatformExecutors`, so they're compiled with
# `-module-alias CPlatformExecutors=_PlatformExecutorsCShims`.
#
# `PlatformExecutors` imports the shim with `internal import`. Clients of the
# builds with library evolution don't load it, but clients of the builds
# without library evolution, such as the static SDKs, do. So, like Foundation's
# `_FoundationCShims`, its headers and a module map go to
# `lib/swift/_PlatformExecutorsCShims` (`lib/swift_static` for the static
# SDKs), where the compiler finds C modules.
set(_platform_executors_c_include_dir "${PROJECT_SOURCE_DIR}/CPlatformExecutors/include")
set(_platform_executors_c_headers
  "${_platform_executors_c_include_dir}/CPlatformExecutors.h")
set(_platform_executors_c_module_dir "${CMAKE_CURRENT_BINARY_DIR}/_PlatformExecutorsCShims")
set(_platform_executors_c_installed_headers)
foreach(header ${_platform_executors_c_headers})
  get_filename_component(header_name "${header}" NAME)
  file(READ "${header}" _header_content)
  # Prefix the C shim linker symbols so they cannot collide with the SwiftPM
  # package's `CPlatformExecutors` symbols in static or dynamic links.
  file(WRITE "${_platform_executors_c_module_dir}/${header_name}"
    "#define CPLATFORM_EXECUTORS_SYMBOL_PREFIX _swift_\n${_header_content}")
  list(APPEND _platform_executors_c_installed_headers
    "${_platform_executors_c_module_dir}/${header_name}")
endforeach()
file(CONFIGURE OUTPUT "${_platform_executors_c_module_dir}/module.modulemap" CONTENT [[
module _PlatformExecutorsCShims {
  header "CPlatformExecutors.h"
  export *
}
]])

add_library(swift_PlatformExecutorsCShims OBJECT
  "${PROJECT_SOURCE_DIR}/CPlatformExecutors/shim.c")
target_compile_definitions(swift_PlatformExecutorsCShims PRIVATE
  _GNU_SOURCE
  CPLATFORM_EXECUTORS_SYMBOL_PREFIX=_swift_)
target_include_directories(swift_PlatformExecutorsCShims PRIVATE
  "${_platform_executors_c_include_dir}")

add_library(swift_SwiftPlatformExecutors
  Internal/ExecutorJob+Sequence.swift
  Internal/JobQueue.swift
  Internal/PriorityQueue.swift
  Internal/TemporaryAllocation.swift
  Internal/UniqueArray.swift
  Internal/UnownedJob+Compare.swift
  PThread/Internal/AsyncDo.swift
  PThread/Internal/Box.swift
  PThread/Internal/ConditionLock.swift
  PThread/Internal/IO/ConditionSelectorBackend.swift
  PThread/Internal/IO/EpollReadinessBackend.swift
  PThread/Internal/IO/EventFileDescriptor.swift
  PThread/Internal/IO/IOBackend.swift
  PThread/Internal/IO/IOWaitStrategy.swift
  PThread/Internal/IO/KQueueReadinessBackend.swift
  PThread/Internal/IO/PlatformIOBackend.swift
  PThread/Internal/IO/ReadinessEvent.swift
  PThread/Internal/IO/TimerFileDescriptor.swift
  PThread/Internal/IO/_IntegerBitPacking.swift
  PThread/Internal/IO/syscall.swift
  PThread/Internal/IO/timespec+duration.swift
  PThread/Internal/PThread.swift
  PThread/Internal/SystemCoreCount.swift
  PThread/Internal/Thread.swift
  PThread/PThreadExecutor.swift
  PThread/PThreadIOBackend.swift
  PThread/PThreadMainExecutor.swift
  PThread/PThreadSerialExecutor.swift
  PThread/PThreadTaskExecutor.swift
  PlatformExecutorFactory.swift
  PlatformSerialExecutor.swift
  PlatformTaskExecutor.swift
  Win32Executor/Win32NativeExecutors.swift)
set_target_properties(swift_SwiftPlatformExecutors PROPERTIES
  Swift_MODULE_NAME _SwiftPlatformExecutors
  Swift_LANGUAGE_VERSION 6)
# The Swift settings of the Package.swift of swift-platform-executors.
# `BuiltinModule` is for `Builtin.stackAlloc`, and
# `AllowRuntimeSymbolDeclarations` for the `@_silgen_name` declarations of
# runtime functions. The sources rely on the implicit import of `_Concurrency`
# for `async`, so it's imported explicitly.
target_compile_options(swift_SwiftPlatformExecutors PRIVATE
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-swift-version 6>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-package-name _SwiftPlatformExecutors>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-upcoming-feature ExistentialAny>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-upcoming-feature MemberImportVisibility>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-upcoming-feature InternalImportsByDefault>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-upcoming-feature NonisolatedNonsendingByDefault>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-experimental-feature Lifetimes>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-experimental-feature BuiltinModule>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-experimental-feature AllowRuntimeSymbolDeclarations>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-Xfrontend -import-module -Xfrontend _Concurrency>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-allowable-client _SwiftConcurrencyDefaultExecutors>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-module-alias CPlatformExecutors=_PlatformExecutorsCShims>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-Xcc -fmodule-map-file=${_platform_executors_c_module_dir}/module.modulemap>")
target_link_options(swift_SwiftPlatformExecutors PRIVATE
  $<$<AND:$<BOOL:${BUILD_SHARED_LIBS}>,$<PLATFORM_ID:Darwin>>:LINKER:-allowable_client,_SwiftConcurrencyDefaultExecutors>)
target_link_libraries(swift_SwiftPlatformExecutors PRIVATE
  swift_PlatformExecutorsCShims
  swiftSynchronization
  swiftCore
  swift_Concurrency
  $<$<PLATFORM_ID:Android>:swiftAndroid>
  $<$<PLATFORM_ID:Linux>:swiftGlibc>
  $<$<PLATFORM_ID:Windows>:swiftCRT>
  $<$<PLATFORM_ID:Windows>:swiftWinSDK>
  $<$<BOOL:${SwiftSwiftDirectRuntime_FOUND}>:swiftSwiftDirectRuntime>)

install(TARGETS swift_SwiftPlatformExecutors
  COMPONENT ${PROJECT_NAME}_runtime
  ARCHIVE DESTINATION "${${PROJECT_NAME}_INSTALL_LIBDIR}"
  LIBRARY DESTINATION "${${PROJECT_NAME}_INSTALL_LIBDIR}"
  RUNTIME DESTINATION "${CMAKE_INSTALL_BINDIR}")
emit_swift_interface(swift_SwiftPlatformExecutors)
install_swift_interface(swift_SwiftPlatformExecutors)

if(BUILD_SHARED_LIBS)
  set(_platform_executors_c_install_dir "${CMAKE_INSTALL_LIBDIR}/swift/_PlatformExecutorsCShims")
else()
  set(_platform_executors_c_install_dir "${CMAKE_INSTALL_LIBDIR}/swift_static/_PlatformExecutorsCShims")
endif()
install(FILES
  ${_platform_executors_c_installed_headers}
  "${_platform_executors_c_module_dir}/module.modulemap"
  DESTINATION "${_platform_executors_c_install_dir}"
  COMPONENT ${PROJECT_NAME}_development)

embed_manifest(swift_SwiftPlatformExecutors)

include("${${PROJECT_NAME}_VENDOR_MODULE_DIR}/swiftPlatformExecutors.cmake" OPTIONAL)
