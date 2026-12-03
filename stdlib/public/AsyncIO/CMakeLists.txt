#===--- CMakeLists.txt - Async I/O library ---------------------------------===#
#
# This source file is part of the Swift.org open source project
#
# Copyright (c) 2026 Apple Inc. and the Swift project authors
# Licensed under Apache License v2.0 with Runtime Library Exception
#
# See https://swift.org/LICENSE.txt for license information
# See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
#
#===------------------------------------------------------------------------===#

# The I/O interfaces of the platform executors (the protocols and vocabulary
# types such as `FileOperationScheduler`), and their implementations: the
# `OperationScheduler` implementations and the I/O of the `pthread` executors.
# It's only built with the experimental I/O
# (SWIFT_ENABLE_EXPERIMENTAL_PLATFORM_EXECUTORS_IO), on the platforms that have
# `PlatformExecutors`.
#
# The sources are in the swift-platform-executors repository.
set(_platform_executors_source_dir "${SWIFT_PLATFORM_EXECUTORS_SOURCE_DIR}/Sources")
file(GLOB_RECURSE _ASYNC_IO_SOURCES CONFIGURE_DEPENDS
  "${_platform_executors_source_dir}/AsyncIO/*.swift"
  "${_platform_executors_source_dir}/CPlatformExecutors/*.c")
# The high level I/O types (`IO/HighLevel`: `File`, `TCPConnection`, ...) are not
# built for now.
list(FILTER _ASYNC_IO_SOURCES EXCLUDE REGEX "/Sources/AsyncIO/IO/HighLevel/")
set(ASYNC_IO_SOURCES)
foreach(source ${_ASYNC_IO_SOURCES})
  file(TO_CMAKE_PATH "${source}" source)
  list(APPEND ASYNC_IO_SOURCES ${source})
endforeach()
message(STATUS "Using swift-platform-executors for AsyncIO (${SWIFT_PLATFORM_EXECUTORS_SOURCE_DIR}).")

# The Swift settings of the Package.swift of swift-platform-executors, with the
# `ExperimentalIO` trait enabled, like those of `PlatformExecutors`.
# `BuiltinModule` is for `Builtin.stackAlloc`, and
# `AllowRuntimeSymbolDeclarations` for the `@_silgen_name` declarations of
# runtime functions.
#
# The package's C shim `CPlatformExecutors` is compiled into this library too,
# like it is into `PlatformExecutors`: the shim's symbols are hidden, so
# `AsyncIO` can't use the copy in `libswiftPlatformExecutors`. The shim is
# built as the module `_PlatformExecutorsCShims` by the PlatformExecutors
# library, whose directory is added first.
set(swift_async_io_compile_flags
  -swift-version 6
  -package-name swift-platform-executors
  -enable-upcoming-feature ExistentialAny
  -enable-upcoming-feature MemberImportVisibility
  -enable-upcoming-feature InternalImportsByDefault
  -enable-upcoming-feature NonisolatedNonsendingByDefault
  -enable-experimental-feature Lifetimes
  -enable-experimental-feature BuiltinModule
  -enable-experimental-feature AllowRuntimeSymbolDeclarations
  -strict-memory-safety
  -D ExperimentalIO
  -Xfrontend -import-module -Xfrontend _Concurrency
  -module-alias CPlatformExecutors=_PlatformExecutorsCShims
  -Xcc -fmodule-map-file=${SWIFTLIB_DIR}/_PlatformExecutorsCShims/module.modulemap)

if(SWIFT_BUILD_STATIC_STDLIB)
  # Explicitly autolink the private collections module, because it is only
  # imported with `internal import`.
  list(APPEND swift_async_io_compile_flags
    -Xfrontend -public-autolink-library -Xfrontend swift_PlatformExecutorsCollections)
endif()

# The experimental io_uring backend on Linux, the `ExperimentalIOUring` trait of
# the package. It imports `SystemPackage` and `SystemSockets` of swift-system,
# which are built as the private modules `_PlatformExecutorsSystem` and
# `_PlatformExecutorsSystemSockets`, with `CSystem` as
# `_PlatformExecutorsSystemCShims`.
set(swift_async_io_linux_compile_flags)
set(swift_async_io_linux_module_depends)
if(SWIFT_ENABLE_EXPERIMENTAL_PLATFORM_EXECUTORS_IO_URING)
  list(APPEND swift_async_io_linux_compile_flags
    -D ExperimentalIOUring
    -module-alias SystemPackage=_PlatformExecutorsSystem
    -module-alias SystemSockets=_PlatformExecutorsSystemSockets
    -module-alias CSystem=_PlatformExecutorsSystemCShims
    -Xcc -fmodule-map-file=${SWIFTLIB_DIR}/_PlatformExecutorsSystemCShims/module.modulemap)
  if(SWIFT_BUILD_STATIC_STDLIB)
    list(APPEND swift_async_io_linux_compile_flags
      -Xfrontend -public-autolink-library -Xfrontend swift_PlatformExecutorsSystem
      -Xfrontend -public-autolink-library -Xfrontend swift_PlatformExecutorsSystemSockets)
  endif()
  list(APPEND swift_async_io_linux_module_depends
    _PlatformExecutorsSystem _PlatformExecutorsSystemSockets)
endif()

add_swift_target_library(swiftAsyncIO ${SWIFT_STDLIB_LIBRARY_BUILD_TYPES} IS_STDLIB
  ${ASYNC_IO_SOURCES}

  SWIFT_MODULE_DEPENDS PlatformExecutors _PlatformExecutorsCollections _Concurrency Synchronization
  SWIFT_MODULE_DEPENDS_ANDROID Android
  SWIFT_MODULE_DEPENDS_LINUX Glibc ${swift_async_io_linux_module_depends}
  SWIFT_MODULE_DEPENDS_LINUX_STATIC Musl
  SWIFT_MODULE_DEPENDS_FREEBSD Glibc
  SWIFT_MODULE_DEPENDS_WINDOWS CRT WinSDK

  LINK_LIBRARIES swiftCore swiftPlatformExecutors swift_PlatformExecutorsCollections

  C_COMPILE_FLAGS
    -D_GNU_SOURCE
    -I${_platform_executors_source_dir}/CPlatformExecutors/include
  SWIFT_COMPILE_FLAGS
    ${SWIFT_STANDARD_LIBRARY_SWIFT_FLAGS}
    ${swift_async_io_compile_flags}
  SWIFT_COMPILE_FLAGS_LINUX
    ${swift_async_io_linux_compile_flags}
  LINK_FLAGS "${SWIFT_RUNTIME_SWIFT_LINK_FLAGS}"

  TARGET_SDKS ANDROID LINUX LINUX_STATIC FREEBSD WINDOWS
  INSTALL_IN_COMPONENT stdlib
)
