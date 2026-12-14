#
# API Notes for the C++ Standard Library
#

# Keep this list in sync with the files installed in
# Runtimes/Overlay/Cxx/std/CMakeLists.txt.
set(apinotes
  std.apinotes
  std_span.apinotes
  std_string_view.apinotes
)

set(output_dir "${SWIFTLIB_DIR}/apinotes")

set(inputs)
set(outputs)
foreach(input ${apinotes})
  list(APPEND inputs "${CMAKE_CURRENT_SOURCE_DIR}/${input}")
  list(APPEND outputs "${output_dir}/${input}")
endforeach()

add_custom_command_target(unused_var
    CUSTOM_TARGET_NAME CxxStdlib-apinotes
    COMMAND ${CMAKE_COMMAND} "-E" "make_directory" "${output_dir}"
    COMMAND ${CMAKE_COMMAND} "-E" "copy_if_different" ${inputs} "${output_dir}/"
    COMMENT "Copying CxxStdlib API Notes to ${output_dir}"
    OUTPUT ${outputs}
    DEPENDS ${inputs})

swift_install_in_component(FILES ${apinotes}
    DESTINATION "lib/swift/apinotes"
    COMPONENT compiler)

set_property(TARGET CxxStdlib-apinotes PROPERTY FOLDER "Miscellaneous")
add_dependencies(sdk-overlay CxxStdlib-apinotes)
add_dependencies(compiler CxxStdlib-apinotes)


set(swift_cxxstdlib_dependencies)
if(NOT DEFINED SWIFT_BUILD_CLANG_OVERLAYS_SKIP_BUILTIN_FLOAT OR NOT SWIFT_BUILD_CLANG_OVERLAYS_SKIP_BUILTIN_FLOAT)
  set(swift_cxxstdlib_dependencies _Builtin_float)
endif()

#
# C++ Standard Library Overlay.
#
# The overlay is fragile (i.e. it does not use library evolution)
# as it's not ABI stable.
set(swift_cxxstdlib_sources
    std.swift
    Chrono.swift
    String.swift
)

set(swift_cxxstdlib_flags
    -cxx-interoperability-mode=default
    -Xfrontend -module-interface-preserve-types-as-written
    -Xfrontend -disable-module-selectors-in-module-interface

    # This flag is unnecessary when building with newer compilers that allow
    # using C++ symbols in resilient overlays (see f4204568).
    -enable-experimental-feature AssumeResilientCxxTypes
    -enable-experimental-feature Lifetimes
    -enable-experimental-feature AllowUnsafeAttribute
    -strict-memory-safety

    # The varying modularization of the C++ standard library on different
    # platforms makes it difficult to enable MemberImportVisibility for this
    # module
    -disable-upcoming-feature MemberImportVisibility

    -Xfrontend -enable-sil-opaque-values
)

add_swift_target_library(swiftCxxStdlib STATIC NO_LINK_NAME IS_STDLIB IS_SWIFT_ONLY
    ${swift_cxxstdlib_sources}

    SWIFT_MODULE_DEPENDS Cxx ${swift_cxxstdlib_dependencies}
    SWIFT_MODULE_DEPENDS_ANDROID Android

    SWIFT_COMPILE_FLAGS ${SWIFT_RUNTIME_SWIFT_COMPILE_FLAGS} ${SWIFT_STANDARD_LIBRARY_SWIFT_FLAGS}
    ${swift_cxxstdlib_flags}

    SWIFT_COMPILE_FLAGS_LINUX
    ${SWIFT_SDK_LINUX_CXX_OVERLAY_SWIFT_COMPILE_FLAGS}

    DEPLOYMENT_VERSION_OSX ${COMPATIBILITY_MINIMUM_DEPLOYMENT_VERSION_OSX}
    DEPLOYMENT_VERSION_IOS ${COMPATIBILITY_MINIMUM_DEPLOYMENT_VERSION_IOS}
    DEPLOYMENT_VERSION_TVOS ${COMPATIBILITY_MINIMUM_DEPLOYMENT_VERSION_TVOS}
    DEPLOYMENT_VERSION_WATCHOS ${COMPATIBILITY_MINIMUM_DEPLOYMENT_VERSION_WATCHOS}
    DEPLOYMENT_VERSION_XROS ${COMPATIBILITY_MINIMUM_DEPLOYMENT_VERSION_XROS}

    LINK_FLAGS "${SWIFT_RUNTIME_SWIFT_LINK_FLAGS}"
    TARGET_SDKS ALL_APPLE_PLATFORMS LINUX LINUX_STATIC WINDOWS ANDROID FREEBSD
    MACCATALYST_BUILD_FLAVOR zippered
    INSTALL_IN_COMPONENT compiler
    INSTALL_BINARY_SWIFTMODULE NON_DARWIN_ONLY
    INSTALL_WITH_SHARED
    DEPENDS libstdcxx-modulemap libcxxshim_modulemap CxxStdlib-apinotes)

# stdlib-less builds skip the upper CMakeLists.txt, so the `embedded-libraries`
# target never gets defined.
if(SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB AND TARGET embedded-libraries)
  # The C++ standard library requires a hosted environment, so only build the
  # overlay for the embedded triples that correspond to the host, and build it
  # without -ffreestanding (for both the Swift and C/C++ parts).
  set(embedded_cxxstdlib_mod_regex)
  set(embedded_cxxstdlib_flags)
  set(embedded_cxxstdlib_depends embedded-cxx cxxshim-embedded CxxStdlib-apinotes)
  if(swift_cxxstdlib_dependencies)
    list(APPEND embedded_cxxstdlib_depends embedded-builtin_float)
  endif()
  if(SWIFT_HOST_VARIANT STREQUAL "macosx")
    set(embedded_cxxstdlib_mod_regex "-apple-macos$")
    # The embedded macOS triples have no SDK of their own; use the macOS SDK
    # to find libc++. Its Swift overlays are never embedded modules, and
    # Embedded Swift can't rebuild them from their interfaces, so keep them
    # off the search path to import the underlying Clang modules directly.
    list(APPEND embedded_cxxstdlib_flags -sdk "${SWIFT_SDK_OSX_PATH}" -nostdlibimport)
  elseif(SWIFT_HOST_VARIANT STREQUAL "linux")
    set(embedded_cxxstdlib_mod_regex "-linux-gnu$")
    list(APPEND embedded_cxxstdlib_depends libstdcxx-embedded)
  endif()

  if(embedded_cxxstdlib_mod_regex)
    add_custom_target(embedded-cxxstdlib)
    add_dependencies(embedded-libraries embedded-cxxstdlib)

    add_embedded_swift_target_library(embedded-cxxstdlib swiftCxxStdlib
        STATIC NO_LINK_NAME IS_STDLIB IS_FRAGILE
        NO_FREESTANDING_CXX
        ${swift_cxxstdlib_sources}

        SWIFT_COMPILE_FLAGS ${swift_cxxstdlib_flags} ${embedded_cxxstdlib_flags}

        ONLY_MOD_REGEX "${embedded_cxxstdlib_mod_regex}"
        DEPENDS ${embedded_cxxstdlib_depends}
        INSTALL_IN_COMPONENT stdlib
    )
  endif()
endif()
