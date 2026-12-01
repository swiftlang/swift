cmake_minimum_required(VERSION 3.29)
# TODO before requiring CMake 4.1 or later
# and/or enforcing CMP0195, please check/update
# the implementation  of `emit_swift_interface`
# in `EmitSwiftInterface.cmake`
# to ensure it keeps laying down nested swiftmodule folders

project(SwiftRuntime LANGUAGES Swift C CXX)

include(ExternalProject)
include(GNUInstallDirs)

set(SwiftRuntime_SWIFTC_SOURCE_DIR "${PROJECT_SOURCE_DIR}/../../")

foreach(lib ${Swift_ENABLE_RUNTIMES})
  string(TOLOWER ${lib} name)
  set(SwiftRuntime_ENABLE_${name} YES)
endforeach()

if(SwiftCore_DIR)
  set(SwiftCore_DIR_FLAG "-DSwiftCore_DIR=${SwiftCore_DIR}")
endif()

if(CMAKE_MAKE_PROGRAM)
  set(MAKE_PROGRAM_FLAG "-DCMAKE_MAKE_PROGRAM=${CMAKE_MAKE_PROGRAM}")
endif()

set(COMMON_OPTIONS
  -DBUILD_SHARED_LIBS=${BUILD_SHARED_LIBS}
  -DSwift_SDKROOT=${Swift_SDKROOT}
  -DCMAKE_BUILD_TYPE=${CMAKE_BUILD_TYPE}
  -DCMAKE_INSTALL_LIBDIR=${CMAKE_INSTALL_LIBDIR}
  -DCMAKE_INSTALL_NAME_DIR=${CMAKE_INSTALL_NAME_DIR}
  -DCMAKE_BUILD_WITH_INSTALL_NAME_DIR=${CMAKE_BUILD_WITH_INSTALL_NAME_DIR}
  -DCMAKE_INSTALL_PREFIX=<INSTALL_DIR>
  -DCMAKE_COLOR_DIAGNOSTICS=${CMAKE_COLOR_DIAGNOSTICS}
  -DCMAKE_C_COMPILER=${CMAKE_C_COMPILER}
  -DCMAKE_CXX_COMPILER=${CMAKE_CXX_COMPILER}
  -DCMAKE_Swift_COMPILER=${CMAKE_Swift_COMPILER}
  -DCMAKE_C_COMPILER_TARGET=${CMAKE_C_COMPILER_TARGET}
  -DCMAKE_CXX_COMPILER_TARGET=${CMAKE_CXX_COMPILER_TARGET}
  -DCMAKE_ASM_COMPILER_TARGET=${CMAKE_ASM_COMPILER_TARGET}
  -DCMAKE_Swift_COMPILER_TARGET=${CMAKE_Swift_COMPILER_TARGET}
  -DCMAKE_FIND_PACKAGE_PREFER_CONFIG=${CMAKE_FIND_PACKAGE_PREFER_CONFIG}
  -DCMAKE_OSX_SYSROOT:PATH=${CMAKE_OSX_SYSROOT}
  ${SwiftCore_DIR_FLAG}
  ${MAKE_PROGRAM_FLAG})

# StringProcessing
if(SwiftRuntime_ENABLE_stringprocessing)
  ExternalProject_Add(StringProcessing
    PREFIX "StringProcessing"
    SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/StringProcessing"
    INSTALL_DIR "${CMAKE_INSTALL_PREFIX}"
    INSTALL_COMMAND ""
    # To ensure incremental builds work as expected
    BUILD_ALWAYS 1
    CMAKE_ARGS
      ${COMMON_OPTIONS})
endif()

# Synchronization
if(SwiftRuntime_ENABLE_synchronization)
  ExternalProject_Add(Synchronization
    PREFIX "Synchronization"
    SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/Synchronization"
    INSTALL_DIR "${CMAKE_INSTALL_PREFIX}"
    INSTALL_COMMAND ""
    # To ensure incremental builds work as expected
    BUILD_ALWAYS 1
    CMAKE_ARGS
      ${COMMON_OPTIONS})
endif()

# Distributed
if(SwiftRuntime_ENABLE_distributed)
  ExternalProject_Add(Distributed
    PREFIX "Distributed"
    SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/Distributed"
    INSTALL_DIR "${CMAKE_INSTALL_PREFIX}"
    INSTALL_COMMAND ""
    # To ensure incremental builds work as expected
    BUILD_ALWAYS 1
    CMAKE_ARGS
      ${COMMON_OPTIONS})
endif()

# COM
if(SwiftRuntime_ENABLE_com)
  ExternalProject_Add(COM
    PREFIX "COM"
    SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/COM"
    INSTALL_DIR "${CMAKE_INSTALL_PREFIX}"
    INSTALL_COMMAND ""
    # To ensure incremental builds work as expected
    BUILD_ALWAYS 1
    CMAKE_ARGS
      ${COMMON_OPTIONS})
endif()

# Differentiation
if(SwiftRuntime_ENABLE_differentiation)
  ExternalProject_Add(Differentiation
    PREFIX "Differentiation"
    SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/Differentiation"
    INSTALL_DIR "${CMAKE_INSTALL_PREFIX}"
    INSTALL_COMMAND ""
    # To ensure incremental builds work as expected
    BUILD_ALWAYS 1
    CMAKE_ARGS
      ${COMMON_OPTIONS})
endif()

# Observation
if(SwiftRuntime_ENABLE_observation)
  ExternalProject_Add(Observation
    PREFIX "Observation"
    SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/Observation"
    INSTALL_DIR "${CMAKE_INSTALL_PREFIX}"
    INSTALL_COMMAND ""
    # To ensure incremental builds work as expected
    BUILD_ALWAYS 1
    CMAKE_ARGS
      ${COMMON_OPTIONS})
endif()

# Runtime
if(SwiftRuntime_ENABLE_runtime)
  ExternalProject_Add(Runtime
    PREFIX "Runtime"
    SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/Runtime"
    INSTALL_DIR "${CMAKE_INSTALL_PREFIX}"
    INSTALL_COMMAND ""
    # To ensure incremental builds work as expected
    BUILD_ALWAYS 1
    CMAKE_ARGS
      ${COMMON_OPTIONS})
endif()

# AsyncIOCore
if(SwiftRuntime_ENABLE_asynciocore)
  ExternalProject_Add(AsyncIOCore
    PREFIX "AsyncIOCore"
    SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/_AsyncIOCore"
    INSTALL_DIR "${CMAKE_INSTALL_PREFIX}"
    INSTALL_COMMAND ""
    # To ensure incremental builds work as expected
    BUILD_ALWAYS 1
    CMAKE_ARGS
      ${COMMON_OPTIONS})
endif()

# PlatformExecutors
if(SwiftRuntime_ENABLE_platformexecutors)
  # It uses `Synchronization`, from the tree of its build.
  if(NOT SwiftRuntime_ENABLE_synchronization)
    message(FATAL_ERROR "PlatformExecutors requires Synchronization")
  endif()
  ExternalProject_Get_Property(Synchronization BINARY_DIR)
  set(_synchronization_binary_dir "${BINARY_DIR}")
  set(_platform_executors_options)
  foreach(option SWIFT_COLLECTIONS_SOURCE_DIR)
    if(DEFINED SwiftPlatformExecutors_${option})
      list(APPEND _platform_executors_options
        -DSwiftPlatformExecutors_${option}=${SwiftPlatformExecutors_${option}})
    endif()
  endforeach()
  ExternalProject_Add(PlatformExecutors
    PREFIX "PlatformExecutors"
    SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/PlatformExecutors"
    DEPENDS Synchronization
    INSTALL_DIR "${CMAKE_INSTALL_PREFIX}"
    INSTALL_COMMAND ""
    # To ensure incremental builds work as expected
    BUILD_ALWAYS 1
    CMAKE_ARGS
      ${COMMON_OPTIONS}
      -DSwiftSynchronization_DIR=${_synchronization_binary_dir}/cmake/SwiftSynchronization
      ${_platform_executors_options})
endif()

# AsyncIO
if(SwiftRuntime_ENABLE_asyncio)
  # It uses `Synchronization`, `PlatformExecutors` and `_AsyncIOCore`, from the
  # trees of their builds.
  if(NOT SwiftRuntime_ENABLE_synchronization OR NOT SwiftRuntime_ENABLE_platformexecutors
     OR NOT SwiftRuntime_ENABLE_asynciocore)
    message(FATAL_ERROR "AsyncIO requires Synchronization, PlatformExecutors and AsyncIOCore")
  endif()
  ExternalProject_Get_Property(Synchronization BINARY_DIR)
  set(_synchronization_binary_dir "${BINARY_DIR}")
  ExternalProject_Get_Property(PlatformExecutors BINARY_DIR)
  set(_platform_executors_binary_dir "${BINARY_DIR}")
  ExternalProject_Get_Property(AsyncIOCore BINARY_DIR)
  set(_async_io_core_binary_dir "${BINARY_DIR}")
  set(_async_io_options)
  foreach(option ENABLE_IO_URING SWIFT_SYSTEM_SOURCE_DIR)
    if(DEFINED SwiftAsyncIO_${option})
      list(APPEND _async_io_options
        -DSwiftAsyncIO_${option}=${SwiftAsyncIO_${option}})
    endif()
  endforeach()
  ExternalProject_Add(AsyncIO
    PREFIX "AsyncIO"
    SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/AsyncIO"
    DEPENDS Synchronization PlatformExecutors AsyncIOCore
    INSTALL_DIR "${CMAKE_INSTALL_PREFIX}"
    INSTALL_COMMAND ""
    # To ensure incremental builds work as expected
    BUILD_ALWAYS 1
    CMAKE_ARGS
      ${COMMON_OPTIONS}
      -DSwiftSynchronization_DIR=${_synchronization_binary_dir}/cmake/SwiftSynchronization
      -DSwiftPlatformExecutors_DIR=${_platform_executors_binary_dir}/cmake/SwiftPlatformExecutors
      -DSwiftAsyncIOCore_DIR=${_async_io_core_binary_dir}/cmake/SwiftAsyncIOCore
      ${_async_io_options})
endif()
