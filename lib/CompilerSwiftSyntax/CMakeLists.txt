if(NOT SWIFT_BUILD_SWIFT_SYNTAX)
  return()
endif()
if(NOT EXISTS "${SWIFT_PATH_TO_SWIFT_SYNTAX_SOURCE}")
  message(SEND_ERROR "swift-syntax is required to build the Swift compiler. Please run update-checkout or specify SWIFT_PATH_TO_SWIFT_SYNTAX_SOURCE")
  return()
endif()

# Build swift-syntax libraries with FetchContent.
function(includeSwiftSyntax)
  set(CMAKE_SYSTEM_PROCESSOR ${SWIFT_HOST_VARIANT_ARCH})
  set(CMAKE_OSX_ARCHITECTURES ${SWIFT_HOST_VARIANT_ARCH})
  set(CMAKE_C_COMPILER_TARGET ${SWIFT_HOST_TRIPLE})
  set(CMAKE_CXX_COMPILER_TARGET ${SWIFT_HOST_TRIPLE})
  set(CMAKE_Swift_COMPILER_TARGET ${SWIFT_HOST_TRIPLE})
  if(SWIFT_HOST_VARIANT_SDK STREQUAL "WINDOWS")
    # Dynamic linking for smaller code size.
    # This was the old approach; keep it on Windows for now
    set(BUILD_SHARED_LIBS ON)
  else()
    # Everywhere else, use static swift-syntax for faster compiler startup
    set(BUILD_SHARED_LIBS OFF)
  endif()
  set(SWIFT_COMPILER_SWIFT_SYNTAX_SHARED ${BUILD_SHARED_LIBS} PARENT_SCOPE)
  set(CMAKE_LIBRARY_OUTPUT_DIRECTORY "${SWIFT_HOST_LIBRARIES_DEST_DIR}/compiler")
  set(CMAKE_ARCHIVE_OUTPUT_DIRECTORY "${SWIFT_HOST_LIBRARIES_DEST_DIR}/compiler")
  if(SWIFT_HOST_VARIANT_SDK MATCHES "LINUX|ANDROID|OPENBSD|FREEBSD")
    set(SWIFT_HOST_LIBRARIES_RPATH "$ORIGIN;$ORIGIN/../../${SWIFT_SDK_${SWIFT_HOST_VARIANT_SDK}_LIB_SUBDIR}")
  endif()

  # Add unique ABI prefix to swift-syntax libraries so that compiler libraries (e.g. sourcekitdInProc)
  # can be used from tools that has its own swift-syntax libraries as SwiftPM dependencies.
  set(SWIFT_MODULE_ABI_NAME_PREFIX "_Compiler")
  set(SWIFTSYNTAX_TARGET_NAMESPACE "_Compiler")
  set(SWIFTSYNTAX_EMIT_MODULE OFF)
  set(SWIFTSYNTAX_NO_STRUCTURE_REFLECTION ON)

  file(TO_CMAKE_PATH "${SWIFT_PATH_TO_SWIFT_SYNTAX_SOURCE}" swift_syntax_path)
  FetchContent_Declare(CompilerSwiftSyntax SOURCE_DIR "${swift_syntax_path}")
  _swift_syntax_workaround_stale_outputs()
  FetchContent_MakeAvailable(CompilerSwiftSyntax)

  # FIXME: Use FetchContent_Declare's EXCLUDE_FROM_ALL after CMake 3.28
  FetchContent_GetProperties(CompilerSwiftSyntax BINARY_DIR binary_dir)
  set_property(DIRECTORY "${binary_dir}" PROPERTY EXCLUDE_FROM_ALL TRUE)
endfunction()
includeSwiftSyntax()

set(compiler_swiftsyntax_libs
  _CompilerSwiftSyntax
  _CompilerSwiftIfConfig
  _CompilerSwiftWarningControl
  _CompilerSwiftLexicalLookup
  _CompilerSwiftOperators
  _CompilerSwiftSyntaxBuilder
  _CompilerSwiftParser
  _CompilerSwiftParserDiagnostics
  _CompilerSwiftCompilerPluginMessageHandling
  _CompilerSwiftSyntaxMacroExpansion
  _CompilerSwiftSyntaxMacros
  _CompilerSwiftBasicFormat
  _CompilerSwiftDiagnostics
  _CompilerSwiftIDEUtils
)

foreach(lib ${compiler_swiftsyntax_libs})
  target_compile_options(${lib} PRIVATE "SHELL:-module-link-name ${lib}")
  _add_swift_caching_compile_options(${lib})
endforeach()

# FIXME(https://github.com/swiftlang/swift/issues/90100): On Windows ARM64 the
# MSVC linker 'link.exe' aborts with LNK1322 (Cortex-A53 erratum #843419
# hazard) while linking SyntaxVisitor.swift.obj. Link swift-syntax with
# lld-link, which emits the hazard workaround.
if(SWIFT_HOST_VARIANT_SDK STREQUAL "WINDOWS" AND
   SWIFT_HOST_VARIANT_ARCH STREQUAL "aarch64" AND
   NOT LLVM_ENABLE_LTO)
  foreach(lib ${compiler_swiftsyntax_libs})
    target_link_options(${lib} PRIVATE "-use-ld=lld-link")
  endforeach()
endif()

if(SWIFT_COMPILER_SWIFT_SYNTAX_SHARED)
  swift_install_in_component(TARGETS ${compiler_swiftsyntax_libs}
    ARCHIVE DESTINATION "lib${LLVM_LIBDIR_SUFFIX}/swift/host/compiler" COMPONENT compiler-swift-syntax-lib
    LIBRARY DESTINATION "lib${LLVM_LIBDIR_SUFFIX}/swift/host/compiler" COMPONENT compiler-swift-syntax-lib
    RUNTIME DESTINATION "bin" COMPONENT compiler-swift-syntax-lib)
endif()
add_dependencies(compiler-swift-syntax-lib ${compiler_swiftsyntax_libs})
