if(("${SWIFT_HOST_VARIANT_SDK}" STREQUAL "${SWIFT_PRIMARY_VARIANT_SDK}") AND
   ("${SWIFT_HOST_VARIANT_ARCH}" STREQUAL "${SWIFT_PRIMARY_VARIANT_ARCH}"))

  set(PLATFORM_SOURCES)
  set(RUNTIME_OBJC_TEST_SOURCES)
  set(RUNTIME_OBJC_TEST_OBJECTS)
  set(PLATFORM_TARGET_LINK_LIBRARIES)

  if(SWIFT_HOST_VARIANT MATCHES "${SWIFT_DARWIN_VARIANTS}")
#   Placeholder for Darwin Foundation tests (currently none)
#    find_library(FOUNDATION_LIBRARY Foundation)
#    list(APPEND PLATFORM_SOURCES
#      YourTestNameHere.mm
#      )
#    # We need to link swiftCore on Darwin because the runtime still relies on
#    # some stdlib hooks to implement SwiftObject.
#    list(APPEND PLATFORM_TARGET_LINK_LIBRARIES
#      ${FOUNDATION_LIBRARY}
#      swiftStdlibUnittest${SWIFT_PRIMARY_VARIANT_SUFFIX}
#      )

    # Link the Objective-C runtime.
    list(APPEND PLATFORM_TARGET_LINK_LIBRARIES "objc")

    # The tests need the internal (non-exported) ObjC parts of the runtime, but
    # these define ObjC classes that would clash with the ones in libswiftCore.
    # So we compile our own copy of them, with the classes renamed.  (See also
    # unittests/runtime/CMakeLists.txt.)
    find_library(FOUNDATION_LIBRARY Foundation)
    list(APPEND PLATFORM_TARGET_LINK_LIBRARIES ${FOUNDATION_LIBRARY})
    set(RUNTIME_OBJC_TEST_SOURCES
      ${SWIFT_SOURCE_DIR}/stdlib/public/runtime/ErrorObject.mm
      ${SWIFT_SOURCE_DIR}/stdlib/public/runtime/SwiftObject.mm
      ${SWIFT_SOURCE_DIR}/stdlib/public/runtime/SwiftValue.mm
      ${SWIFT_SOURCE_DIR}/stdlib/public/runtime/ReflectionMirrorObjC.mm
      ${SWIFT_SOURCE_DIR}/stdlib/public/runtime/ObjCRuntimeGetImageNameFromClass.mm)
    set_source_files_properties(${RUNTIME_OBJC_TEST_SOURCES} PROPERTIES
      COMPILE_DEFINITIONS
        "SWIFT_RUNTIME_TESTS_RENAME_OBJC_CLASSES;SWIFT_TARGET_LIBRARY_NAME=swiftRuntimeCore;__SwiftNSErrorLayoutStandin=__SwiftNSErrorLayoutStandinForTests;__SwiftNativeNSError=__SwiftNativeNSErrorForTests")
  elseif(SWIFT_HOST_VARIANT STREQUAL "linux")
    if(SWIFT_HOST_VARIANT_ARCH MATCHES "armv6|armv7|i686")
      list(APPEND PLATFORM_TARGET_LINK_LIBRARIES
        "atomic"
        )
    endif()
  elseif(SWIFT_HOST_VARIANT STREQUAL "freebsd")
    find_library(EXECINFO_LIBRARY execinfo)
    list(APPEND PLATFORM_TARGET_LINK_LIBRARIES
      ${EXECINFO_LIBRARY}
      )
  elseif(SWIFT_HOST_VARIANT STREQUAL "windows")
    list(APPEND PLATFORM_TARGET_LINK_LIBRARIES DbgHelp;Synchronization)
  endif()

  # On non-Darwin platforms there are no ObjC classes to clash, so just use the
  # objects from the runtime build.
  if(NOT RUNTIME_OBJC_TEST_SOURCES)
    set(RUNTIME_OBJC_TEST_OBJECTS
      $<TARGET_OBJECTS:swiftRuntimeCoreObjC${SWIFT_PRIMARY_VARIANT_SUFFIX}>)
  endif()

  add_swift_unittest(SwiftRuntimeLongTests IS_TARGET_TEST
    LongRefcounting.cpp
    ../Stdlib.cpp
    ${PLATFORM_SOURCES}
    ${RUNTIME_OBJC_TEST_SOURCES}

    # The runtime tests link to internal runtime symbols, which aren't exported
    # from the swiftCore dylib, so we need to link to both the runtime archive
    # and the stdlib.
    $<TARGET_OBJECTS:swiftRuntimeCore${SWIFT_PRIMARY_VARIANT_SUFFIX}>
    ${RUNTIME_OBJC_TEST_OBJECTS}
    $<TARGET_OBJECTS:swiftLLVMSupport${SWIFT_PRIMARY_VARIANT_SUFFIX}>
    $<TARGET_OBJECTS:swiftDemangling${SWIFT_PRIMARY_VARIANT_SUFFIX}>
    )

  # The local stdlib implementation provides definitions of the swiftCore
  # interfaces to avoid pulling in swiftCore itself.  Build the
  # SwiftRuntimeLongTests with swiftCore_EXPORTS to permit exporting the stdlib
  # interfaces.
  target_compile_definitions(SwiftRuntimeLongTests
                             PRIVATE
                               swiftCore_EXPORTS
                               SWIFT_INLINE_NAMESPACE=__runtime)

  # FIXME: cross-compile for all variants.
  target_link_libraries(SwiftRuntimeLongTests
    PRIVATE
    swiftCore${SWIFT_PRIMARY_VARIANT_SUFFIX}
    swiftThreading${SWIFT_PRIMARY_VARIANT_SUFFIX}
    ${PLATFORM_TARGET_LINK_LIBRARIES}
    ${swift_runtime_test_extra_libraries}
    )
endif()

