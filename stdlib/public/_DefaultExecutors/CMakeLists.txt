#===--- CMakeLists.txt - Default executors of the platform -----------------===#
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

# The executors that a program installs as its main and default executors, and
# `DefaultPlatformExecutorsFactory`, which picks them for the platform. SILGen
# installs it at the `async` entry point of a program that loads the module,
# unless the program declares its own `DefaultExecutorFactory`. With the
# experimental frontend flag `-enable-implicit-default-executors-module-import`,
# every source file imports the module implicitly.
#
# The executors are the ones of `PlatformExecutors`, which the module depends
# on, so it only compiles `DefaultExecutors.swift`. On the platforms that don't
# have `PlatformExecutors`, the factory is the cooperative executor of
# `_Concurrency`. With the experimental I/O, the module also depends on
# `AsyncIO`, for the default operation scheduler that it will provide.
set(swift_default_executors_compile_flags
  -swift-version 6
  -package-name swift-platform-executors
  -enable-upcoming-feature ExistentialAny
  -enable-upcoming-feature MemberImportVisibility
  -enable-upcoming-feature InternalImportsByDefault
  -enable-upcoming-feature NonisolatedNonsendingByDefault
  -strict-memory-safety
  -Xfrontend -import-module -Xfrontend _Concurrency)
set(swift_default_executors_module_depends PlatformExecutors _Concurrency)
set(swift_default_executors_link_libraries swiftCore swiftPlatformExecutors)
if(SWIFT_ENABLE_ASYNC_IO)
  # The same condition as the `ExperimentalIO` trait of the package.
  list(APPEND swift_default_executors_compile_flags -D ExperimentalIO)
  list(APPEND swift_default_executors_module_depends AsyncIO)
  list(APPEND swift_default_executors_link_libraries swiftAsyncIO)
endif()

add_swift_target_library(swift_DefaultExecutors ${SWIFT_STDLIB_LIBRARY_BUILD_TYPES} IS_STDLIB
  DefaultExecutors.swift

  SWIFT_MODULE_DEPENDS ${swift_default_executors_module_depends}

  LINK_LIBRARIES ${swift_default_executors_link_libraries}

  SWIFT_COMPILE_FLAGS
    ${SWIFT_STANDARD_LIBRARY_SWIFT_FLAGS}
    ${swift_default_executors_compile_flags}
  LINK_FLAGS "${SWIFT_RUNTIME_SWIFT_LINK_FLAGS}"

  TARGET_SDKS ANDROID LINUX LINUX_STATIC FREEBSD WINDOWS
  INSTALL_IN_COMPONENT stdlib
)
