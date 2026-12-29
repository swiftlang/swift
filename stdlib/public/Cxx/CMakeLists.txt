list(APPEND CMAKE_MODULE_PATH ${CMAKE_CURRENT_LIST_DIR}/../../cmake/modules)
include(StdlibOptions)

set(SWIFT_CXX_DEPS symlink_clang_headers)
if(SWIFT_STDLIB_SUPPORT_BACK_DEPLOYMENT)
  list(APPEND SWIFT_CXX_DEPS copy-legacy-layouts)
endif()

set(SWIFT_CXX_SOURCES
    CxxConvertibleToBool.swift
    CxxConvertibleToCollection.swift
    CxxDictionary.swift
    CxxPair.swift
    CxxOptional.swift
    CxxSet.swift
    CxxRandomAccessCollection.swift
    CxxSequence.swift
    CxxIterable.swift
    CxxVector.swift
    CxxSpan.swift
    UnsafeCxxIterators.swift
)

set(SWIFT_CXX_FLAGS
    -cxx-interoperability-mode=default
    -enable-experimental-feature BuiltinModule
    -enable-experimental-feature AllowUnsafeAttribute
    -enable-experimental-feature Lifetimes
    -enable-experimental-feature SuppressedAssociatedTypesWithDefaults
    -enable-experimental-feature OnceFunctions
    -strict-memory-safety
    # This module should not pull in the C++ standard library, so we disable it explicitly.
    # For functionality that depends on the C++ stdlib, use C++ stdlib overlay (`swiftstd` module).
    -Xcc -nostdinc++
)

add_swift_target_library(swiftCxx STATIC NO_LINK_NAME IS_STDLIB IS_SWIFT_ONLY
    ${SWIFT_CXX_SOURCES}

    SWIFT_COMPILE_FLAGS ${SWIFT_RUNTIME_SWIFT_COMPILE_FLAGS} ${SWIFT_STANDARD_LIBRARY_SWIFT_FLAGS}
    ${SWIFT_CXX_FLAGS}
    -Xfrontend -enable-sil-opaque-values

    DEPLOYMENT_VERSION_OSX ${COMPATIBILITY_MINIMUM_DEPLOYMENT_VERSION_OSX}
    DEPLOYMENT_VERSION_IOS ${COMPATIBILITY_MINIMUM_DEPLOYMENT_VERSION_IOS}
    DEPLOYMENT_VERSION_TVOS ${COMPATIBILITY_MINIMUM_DEPLOYMENT_VERSION_TVOS}
    DEPLOYMENT_VERSION_WATCHOS ${COMPATIBILITY_MINIMUM_DEPLOYMENT_VERSION_WATCHOS}
    DEPLOYMENT_VERSION_XROS ${COMPATIBILITY_MINIMUM_DEPLOYMENT_VERSION_XROS}

    LINK_FLAGS "${SWIFT_RUNTIME_SWIFT_LINK_FLAGS}"
    DEPENDS ${SWIFT_CXX_DEPS}
    MACCATALYST_BUILD_FLAVOR zippered
    INSTALL_IN_COMPONENT compiler
    INSTALL_BINARY_SWIFTMODULE NON_DARWIN_ONLY
    INSTALL_WITH_SHARED)

# stdlib-less builds skip the upper CMakeLists.txt, so the `embedded-libraries`
# target never gets defined.
if(SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB AND TARGET embedded-libraries)
  add_custom_target(embedded-cxx)
  add_dependencies(embedded-libraries embedded-cxx)

  # On Embedded targets, the overlay is installed along with the stdlib. This
  # is different from regular Swift, where the C++ interop overlays are
  # installed along with the toolchain due to being version-locked to the
  # compiler.
  add_embedded_swift_target_library(embedded-cxx swiftCxx
      STATIC NO_LINK_NAME IS_STDLIB IS_FRAGILE
      ${SWIFT_CXX_SOURCES}

      SWIFT_COMPILE_FLAGS ${SWIFT_CXX_FLAGS}
      -Xfrontend -enable-sil-opaque-values

      DEPENDS embedded-stdlib
      INSTALL_IN_COMPONENT stdlib
  )
endif()

add_subdirectory(libstdcxx)
add_subdirectory(std)
add_subdirectory(cxxshim)
