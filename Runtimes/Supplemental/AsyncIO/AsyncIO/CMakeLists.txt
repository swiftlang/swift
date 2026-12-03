# The I/O interfaces of the platform executors (the protocols and vocabulary
# types such as `FileOperationScheduler`), and their implementations: the
# `OperationScheduler` implementations and the I/O of the `pthread` executors.
#
# Resync.cmake copies the sources from the `AsyncIO` and `CPlatformExecutors`
# targets of the swift-platform-executors checkout. The sources guard the code
# of each platform with `#if`, so all of them are built on every platform.

# The package's C shim `CPlatformExecutors` is compiled into this library too,
# like it is into `PlatformExecutors`: the shim's symbols are hidden, so
# `AsyncIO` can't use the copy in `libswiftPlatformExecutors`. The shim is the
# module `_PlatformExecutorsCShims`, like in the PlatformExecutors project, so
# that its installed headers and module map are shared.
set(_platform_executors_c_include_dir "${PROJECT_SOURCE_DIR}/CPlatformExecutors/include")
set(_platform_executors_c_module_dir "${CMAKE_CURRENT_BINARY_DIR}/_PlatformExecutorsCShims")
configure_file("${_platform_executors_c_include_dir}/CPlatformExecutors.h"
  "${_platform_executors_c_module_dir}/CPlatformExecutors.h" COPYONLY)
file(CONFIGURE OUTPUT "${_platform_executors_c_module_dir}/module.modulemap" CONTENT [[
module _PlatformExecutorsCShims {
  header "CPlatformExecutors.h"
  export *
}
]])

add_library(swift_AsyncIOCShims OBJECT
  "${PROJECT_SOURCE_DIR}/CPlatformExecutors/shim.c")
target_compile_definitions(swift_AsyncIOCShims PRIVATE
  _GNU_SOURCE)
target_include_directories(swift_AsyncIOCShims PRIVATE
  "${_platform_executors_c_include_dir}")

add_library(swiftAsyncIO
  IO/LowLevel/FileOperationScheduler.swift
  IO/LowLevel/IOError.swift
  IO/LowLevel/IPv4Address.swift
  IO/LowLevel/IPv6Address.swift
  IO/LowLevel/LeasedBuffer.swift
  IO/LowLevel/OperationScheduler.swift
  IO/LowLevel/ReceivedDatagram.swift
  IO/LowLevel/SocketAddress.swift
  IO/LowLevel/SocketShutdownDirection.swift
  IO/LowLevel/TCPSocketOperationScheduler.swift
  IO/LowLevel/UDPSocketOperationScheduler.swift
  Internal/AsyncTemporaryAllocation.swift
  Internal/AsyncUnsafePointer.swift
  Internal/TemporaryAllocation.swift
  Internal/UniqueArray.swift
  PThread/Internal/BlockingWorkQueue.swift
  PThread/Internal/IO/EpollReadinessBackend.swift
  PThread/Internal/IO/FileSyscall.swift
  PThread/Internal/IO/IOBackend.swift
  PThread/Internal/IO/IOError+SyscallError.swift
  PThread/Internal/IO/IOOperation.swift
  PThread/Internal/IO/IOUringBackend.swift
  PThread/Internal/IO/KQueueReadinessBackend.swift
  PThread/Internal/IO/PlatformIOBackend.swift
  PThread/Internal/IO/PThreadExecutor+FileOperations.swift
  PThread/Internal/IO/PThreadExecutor+IOOperations.swift
  PThread/Internal/IO/PThreadExecutor+TCPSocketOperations.swift
  PThread/Internal/IO/PThreadExecutor+UDPSocketOperations.swift
  PThread/Internal/IO/PThreadIOEventLoop.swift
  PThread/Internal/IO/PThreadPoolIOState.swift
  PThread/Internal/IO/PThreadTaskExecutor+FileOperations.swift
  PThread/Internal/IO/PThreadTaskExecutor+TCPSocketOperations.swift
  PThread/Internal/IO/PThreadTaskExecutor+UDPSocketOperations.swift
  PThread/Internal/IO/ReadinessOperations.swift
  PThread/Internal/IO/SocketAddress+POSIX.swift
  PThread/Internal/IO/SocketSyscall.swift
  PThread/PThreadFile.swift
  PThread/PThreadIOBackend.swift
  PThread/PThreadTCPConnection.swift
  PThread/PThreadTCPListener.swift
  PThread/PThreadUDPSocket.swift
  PThread/WithExecutor+IO.swift)
set_target_properties(swiftAsyncIO PROPERTIES
  Swift_MODULE_NAME AsyncIO
  Swift_LANGUAGE_VERSION 6)
# The Swift settings of the Package.swift of swift-platform-executors, with the
# `ExperimentalIO` trait enabled, the same as for `PlatformExecutors`.
# `BuiltinModule` is for `Builtin.stackAlloc`, and
# `AllowRuntimeSymbolDeclarations` for the `@_silgen_name` declarations of
# runtime functions. The sources rely on the implicit import of `_Concurrency`
# for `async`, so it's imported explicitly.
target_compile_options(swiftAsyncIO PRIVATE
  "$<$<AND:$<BOOL:${${PROJECT_NAME}_ENABLE_LIBRARY_EVOLUTION}>,$<COMPILE_LANGUAGE:Swift>>:-enable-library-evolution>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-package-name swift-platform-executors>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-upcoming-feature ExistentialAny>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-upcoming-feature MemberImportVisibility>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-upcoming-feature InternalImportsByDefault>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-upcoming-feature NonisolatedNonsendingByDefault>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-experimental-feature Lifetimes>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-experimental-feature BuiltinModule>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-enable-experimental-feature AllowRuntimeSymbolDeclarations>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-D ExperimentalIO>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-Xfrontend -import-module -Xfrontend _Concurrency>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-module-alias CPlatformExecutors=_PlatformExecutorsCShims>"
  "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-Xcc -fmodule-map-file=${_platform_executors_c_module_dir}/module.modulemap>")
# The declarations use the `SwiftPlatformExecutors` availability macros, keyed
# by the version of swift-platform-executors. Define each of them with the
# availability of the `SwiftStdlib` macro that
# utils/platform-executors-availability-macros.def maps it to.
set(_platform_executors_availability_file
  "${${PROJECT_NAME}_SWIFTC_SOURCE_DIR}/utils/platform-executors-availability-macros.def")
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS
  "${_platform_executors_availability_file}")
file(STRINGS "${_platform_executors_availability_file}"
  _platform_executors_availability REGEX "^SwiftPlatformExecutors ")
file(STRINGS "${${PROJECT_NAME}_SWIFTC_SOURCE_DIR}/utils/availability-macros.def"
  _platform_executors_stdlib_availability REGEX "^SwiftStdlib ")
foreach(mapping ${_platform_executors_availability})
  # For example `SwiftPlatformExecutors 0.1.0:SwiftStdlib 6.5`.
  string(REGEX MATCH "^([^:]+):[ \t]*(.*[^ \t])[ \t]*$" _ "${mapping}")
  set(macro "${CMAKE_MATCH_1}")
  set(stdlib_macro "${CMAKE_MATCH_2}:")
  string(LENGTH "${stdlib_macro}" stdlib_macro_length)
  set(definition)
  foreach(stdlib_definition ${_platform_executors_stdlib_availability})
    string(FIND "${stdlib_definition}" "${stdlib_macro}" position)
    if(position EQUAL 0)
      string(SUBSTRING "${stdlib_definition}" ${stdlib_macro_length} -1 availability)
      set(definition "${macro}:${availability}")
    endif()
  endforeach()
  if(NOT definition)
    message(FATAL_ERROR "'${mapping}' in ${_platform_executors_availability_file} refers to a macro that is not in utils/availability-macros.def")
  endif()
  target_compile_options(swiftAsyncIO PRIVATE
    "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-Xfrontend -define-availability -Xfrontend \"${definition}\">")
endforeach()
if(NOT BUILD_SHARED_LIBS)
  # Explicitly autolink the private collections module, because it is only
  # imported with `internal import`.
  target_compile_options(swiftAsyncIO PRIVATE
    "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-Xfrontend -public-autolink-library -Xfrontend swift_PlatformExecutorsCollections>")
endif()
# The experimental io_uring backend, the `ExperimentalIOUring` trait of the
# package. It imports `SystemPackage` and `SystemSockets` of swift-system, which
# are built as the private modules `_PlatformExecutorsSystem` and
# `_PlatformExecutorsSystemSockets`, with `CSystem` as
# `_PlatformExecutorsSystemCShims`.
if(SwiftAsyncIO_ENABLE_IO_URING)
  target_compile_options(swiftAsyncIO PRIVATE
    "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-D ExperimentalIOUring>"
    "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-module-alias SystemPackage=_PlatformExecutorsSystem>"
    "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-module-alias SystemSockets=_PlatformExecutorsSystemSockets>"
    "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-module-alias CSystem=_PlatformExecutorsSystemCShims>"
    "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-Xcc -fmodule-map-file=${SwiftAsyncIO_SYSTEM_C_MODULE_MAP}>")
  if(NOT BUILD_SHARED_LIBS)
    target_compile_options(swiftAsyncIO PRIVATE
      "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-Xfrontend -public-autolink-library -Xfrontend swift_PlatformExecutorsSystem>"
      "$<$<COMPILE_LANGUAGE:Swift>:SHELL:-Xfrontend -public-autolink-library -Xfrontend swift_PlatformExecutorsSystemSockets>")
  endif()
  target_link_libraries(swiftAsyncIO PRIVATE
    swift_PlatformExecutorsSystem
    swift_PlatformExecutorsSystemSockets)
endif()
target_link_libraries(swiftAsyncIO PRIVATE
  swift_AsyncIOCShims
  swiftPlatformExecutors
  swift_PlatformExecutorsCollections
  swiftSynchronization
  swiftCore
  swift_Concurrency
  $<$<PLATFORM_ID:Android>:swiftAndroid>
  $<$<PLATFORM_ID:Linux>:swiftGlibc>
  $<$<PLATFORM_ID:Windows>:swiftCRT>
  $<$<PLATFORM_ID:Windows>:swiftWinSDK>
  $<$<BOOL:${SwiftSwiftDirectRuntime_FOUND}>:swiftSwiftDirectRuntime>)

install(TARGETS swiftAsyncIO
  COMPONENT ${PROJECT_NAME}_runtime
  ARCHIVE DESTINATION "${${PROJECT_NAME}_INSTALL_LIBDIR}"
  LIBRARY DESTINATION "${${PROJECT_NAME}_INSTALL_LIBDIR}"
  RUNTIME DESTINATION "${CMAKE_INSTALL_BINDIR}")
emit_swift_interface(swiftAsyncIO)
install_swift_interface(swiftAsyncIO)

embed_manifest(swiftAsyncIO)

include("${${PROJECT_NAME}_VENDOR_MODULE_DIR}/swiftAsyncIO.cmake" OPTIONAL)
