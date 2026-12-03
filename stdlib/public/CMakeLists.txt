add_subdirectory(LLVMSupport)

set(SWIFT_RUNTIME_CXX_FLAGS)
set(SWIFT_RUNTIME_LINK_FLAGS)
set(SWIFT_RUNTIME_SWIFT_COMPILE_FLAGS)
set(SWIFT_RUNTIME_SWIFT_LINK_FLAGS)

if(SWIFT_RUNTIME_USE_SANITIZERS)
  # TODO: Refactor this
  if("Thread" IN_LIST SWIFT_RUNTIME_USE_SANITIZERS)
    list(APPEND SWIFT_RUNTIME_CXX_FLAGS "-fsanitize=thread")
    list(APPEND SWIFT_RUNTIME_LINK_FLAGS "-fsanitize=thread")
    list(APPEND SWIFT_RUNTIME_SWIFT_COMPILE_FLAGS "-sanitize=thread")
    list(APPEND SWIFT_RUNTIME_SWIFT_LINK_FLAGS "-fsanitize=thread")
  endif()
endif()

if(SWIFT_STDLIB_SIL_DEBUGGING)
  list(APPEND SWIFT_RUNTIME_SWIFT_COMPILE_FLAGS "-Xfrontend" "-sil-based-debuginfo")
endif()

option(SWIFT_RUNTIME_DYLD_SHARED_CACHE_COMPATIBLE
       "On Darwin platforms, link the standard library in a way that
       allows inclusion in the dyld shared cache"
       FALSE)

if(CMAKE_SYSTEM_NAME STREQUAL "Darwin" AND
   LLVM_LINKER_IS_APPLE AND
   NOT SWIFT_RUNTIME_DYLD_SHARED_CACHE_COMPATIBLE)
  set(shared_cache_link_flags "LINKER:-not_for_dyld_shared_cache")
  list(APPEND SWIFT_RUNTIME_LINK_FLAGS ${shared_cache_link_flags})
  list(APPEND SWIFT_RUNTIME_SWIFT_LINK_FLAGS ${shared_cache_link_flags})
endif()

if(SWIFT_STDLIB_ENABLE_LAZY_LINK)
  list(APPEND SWIFT_RUNTIME_CXX_FLAGS "-DSWIFT_STDLIB_ENABLE_LAZY_LINK")

  # We lazy link these libraries to avoid loading them unnecessarily, and upward
  # link to indicate that this shouldn't be considered part of a dependency
  # cycle.
  list(APPEND SWIFT_RUNTIME_SWIFT_LINK_FLAGS "-Wl,-lazy_framework,CoreFoundation")
  list(APPEND SWIFT_RUNTIME_SWIFT_LINK_FLAGS "-Wl,-upward_framework,CoreFoundation")
  list(APPEND SWIFT_RUNTIME_SWIFT_LINK_FLAGS "-Wl,-lazy_framework,Foundation")
  list(APPEND SWIFT_RUNTIME_SWIFT_LINK_FLAGS "-Wl,-upward_framework,Foundation")
  list(APPEND SWIFT_RUNTIME_SWIFT_LINK_FLAGS "-Wl,-lazy-lswiftObjectiveC")
  list(APPEND SWIFT_RUNTIME_SWIFT_LINK_FLAGS "-Wl,-upward-lswiftObjectiveC")
endif()

# Build the runtime with -Wall to catch, e.g., uninitialized variables
# warnings.
if(SWIFT_COMPILER_IS_MSVC_LIKE)
  list(APPEND SWIFT_RUNTIME_CXX_FLAGS "/W3")
else()
  list(APPEND SWIFT_RUNTIME_CXX_FLAGS "-Wall")
endif()

set(SWIFT_RUNTIME_CORE_CXX_FLAGS "${SWIFT_RUNTIME_CXX_FLAGS}")
set(SWIFT_RUNTIME_CORE_LINK_FLAGS "${SWIFT_RUNTIME_LINK_FLAGS}")

if(CMAKE_SYSTEM_NAME STREQUAL "CYGWIN")
  list(APPEND SWIFT_RUNTIME_CORE_CXX_FLAGS "-mcmodel=large")
elseif(CMAKE_SYSTEM_NAME STREQUAL "OpenBSD")
  list(APPEND SWIFT_RUNTIME_CORE_CXX_FLAGS "-xc++")
endif()

# We should avoid non-literals in format strings, or appropriately mark
# functions.
check_cxx_compiler_flag("-Wformat-nonliteral -Werror=format-nonliteral" CXX_SUPPORTS_FORMAT_NONLITERAL_WARNING)
if (CXX_SUPPORTS_FORMAT_NONLITERAL_WARNING)
  list(APPEND SWIFT_RUNTIME_CORE_CXX_FLAGS "-Wformat-nonliteral"
    "-Werror=format-nonliteral")
endif()

# C++ code in the runtime and standard library should generally avoid
# introducing static constructors or destructors.
check_cxx_compiler_flag("-Wglobal-constructors -Werror=global-constructors" CXX_SUPPORTS_GLOBAL_CONSTRUCTORS_WARNING)
if(CXX_SUPPORTS_GLOBAL_CONSTRUCTORS_WARNING)
  list(APPEND SWIFT_RUNTIME_CORE_CXX_FLAGS "-Wglobal-constructors"
    "-Werror=global-constructors")
endif()

# C++ code in the runtime and standard library should generally avoid
# introducing static constructors or destructors.
check_cxx_compiler_flag("-Wexit-time-destructors -Werror=exit-time-destructors" CXX_SUPPORTS_EXIT_TIME_DESTRUCTORS_WARNING)
if(CXX_SUPPORTS_EXIT_TIME_DESTRUCTORS_WARNING)
  list(APPEND SWIFT_RUNTIME_CORE_CXX_FLAGS "-Wexit-time-destructors"
    "-Werror=exit-time-destructors")
endif()

add_subdirectory(SwiftShims/swift/shims)
add_subdirectory(CommandLineSupport)
add_subdirectory(Threading)

# This static library is shared across swiftCore and swiftRemoteInspection
if(SWIFT_BUILD_STDLIB OR SWIFT_BUILD_REMOTE_MIRROR)
  # TODO: due to the use of `add_swift_target_library` rather than `add_library`
  # we cannot use `target_sources` and thus must resort to list manipulations to
  # adjust the source list.
  set(swiftDemanglingSources
    "${SWIFT_SOURCE_DIR}/lib/Demangling/Ownership.cpp"
    "${SWIFT_SOURCE_DIR}/lib/Demangling/Context.cpp"
    "${SWIFT_SOURCE_DIR}/lib/Demangling/Demangler.cpp"
    "${SWIFT_SOURCE_DIR}/lib/Demangling/ManglingUtils.cpp"
    "${SWIFT_SOURCE_DIR}/lib/Demangling/NodePrinter.cpp"
    "${SWIFT_SOURCE_DIR}/lib/Demangling/Punycode.cpp"
    "${SWIFT_SOURCE_DIR}/lib/Demangling/Remangler.cpp"
    "${SWIFT_SOURCE_DIR}/lib/Demangling/NodeDumper.cpp"
    "${SWIFT_SOURCE_DIR}/lib/Demangling/DemanglingErrorHandling.cpp")
  set(swift_demangling_cflags)

  if(SWIFT_RUNTIME_CRASH_REPORTER_CLIENT)
  list(APPEND swift_demangling_cflags
      "-DSWIFT_HAVE_CRASHREPORTERCLIENT=1")
  endif()

  # The old mangling support is only needed on platforms with ObjC.
  if(SWIFT_STDLIB_ENABLE_OBJC_INTEROP)
    list(APPEND swiftDemanglingSources
      "${SWIFT_SOURCE_DIR}/lib/Demangling/OldDemangler.cpp"
      "${SWIFT_SOURCE_DIR}/lib/Demangling/OldRemangler.cpp"
      )
    list(APPEND swift_demangling_cflags -DSWIFT_SUPPORT_OLD_MANGLING=1)
  else()
    list(APPEND swift_demangling_cflags -DSWIFT_SUPPORT_OLD_MANGLING=0)
  endif()

  if(SWIFT_STDLIB_HAS_TYPE_PRINTING)
    list(APPEND swift_demangling_cflags -DSWIFT_STDLIB_HAS_TYPE_PRINTING)
  endif()

  # Gold LTO is unsupported. To prevent tests from failing when building
  # with LTO, force swiftDemangling library to compile without LTO for Linux.
  add_swift_target_library(swiftDemangling OBJECT_LIBRARY
    ${swiftDemanglingSources}
    C_COMPILE_FLAGS
      -DswiftCore_EXPORTS
      ${swift_demangling_cflags}
    C_COMPILE_FLAGS_LINUX -fno-lto
    INSTALL_IN_COMPONENT never_install)
endif()

option(SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB
      "Enable build of the embedded Swift standard library and runtime"
      TRUE)

option(SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB_CROSS_COMPILING
      "Enable build of the embedded Swift standard library and runtime for cross-compiling targets"
      FALSE)

option(SWIFT_USE_SWIFT_EMBEDDED_PLATFORM
       "Whether to build the Embedded Swift standard library using the hooks in swift/EmbeddedPlatform.h"
       TRUE)

set(SWIFT_EMBEDDED_PLATFORM_ABSTRACTION_LAYER_TRIPLE_REGEX "" CACHE STRING
    "If non-empty, embedded Swift target triples matching this regex are
    built using the platform abstraction layer (hooks in
    swift/EmbeddedPlatform.h). This is the per-triple analogue of
    SWIFT_USE_SWIFT_EMBEDDED_PLATFORM (which turns the abstraction layer on
    for every embedded triple); the two are OR'd together, so a triple
    uses the abstraction layer when either the global option is TRUE or the
    regex matches.")

set(SWIFT_EMBEDDED_STDLIB_INTERFACE_CGM_TRIPLE_REGEX "" CACHE STRING
    "If non-empty, embedded Swift target triples matching this regex are
    built using the Interface code-generation model. Their libraries' object
    files contain real code (rather than the empty/stub objects produced for
    the default Inlinable model), and clients reference the library's strong
    external symbols instead of re-emitting `linkonce_odr` copies. Because
    those archives are what clients link against, they are installed into
    lib/swift/embedded/<triple>/ alongside the swiftmodules.")

set(SWIFT_EMBEDDED_STDLIB_LTO_TRIPLE_REGEX "" CACHE STRING
    "If non-empty, embedded Swift target triples matching this regex are
    compiled with LLVM LTO (-lto=<type>). This is orthogonal to
    SWIFT_EMBEDDED_STDLIB_INTERFACE_CGM_TRIPLE_REGEX — enabling LTO on
    triples that still use the default (empty-object-file) code-generation
    model is harmless but produces no meaningful bitcode; you almost always
    want to select the same triple set for both.")

set(SWIFT_EMBEDDED_LTO_TYPE "llvm-full" CACHE STRING
    "LTO type for embedded Swift libraries selected by
SWIFT_EMBEDDED_STDLIB_LTO_TRIPLE_REGEX. Either 'llvm-thin' or
'llvm-full'.")

set(SWIFT_EMBEDDED_STDLIB_EXTRA_TARGET_TRIPLES "" CACHE STRING
    "List of extra target triples to build the embedded Swift standard library for")

set(SWIFT_EMBEDDED_STDLIB_SDKS_FOR_TARGET_TRIPLES "" CACHE STRING
    "List of SDKs to use for target triples, in the form triple@sdkpath.
    Using this variable precludes setting directly the value for  SWIFT_SDK_embedded_ARCH_\$\{ARCH\}_PATH")

set(SWIFT_EMBEDDED_STDLIB_ARCHIVER_FOR_NON_DARWIN_PLATFORMS_UNDER_MACOS "${SWIFT_NATIVE_LLVM_TOOLS_PATH}/llvm-ar;crsU"
    CACHE STRING
    "Archiver to use when building static archives for non Darwin platform targeting the macOS SDK.
    This is required when using Xcode 26.4 beta 1 and later.")

if(SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB AND SWIFT_HOST_VARIANT STREQUAL "macosx")
  list(GET SWIFT_EMBEDDED_STDLIB_ARCHIVER_FOR_NON_DARWIN_PLATFORMS_UNDER_MACOS 0 ARCHIVER_EXECUTABLE)
  if(NOT EXISTS "${ARCHIVER_EXECUTABLE}" OR IS_DIRECTORY "${ARCHIVER_EXECUTABLE}")
    message(WARNING "'${ARCHIVER_EXECUTABLE}' is not a valid program, unsetting SWIFT_EMBEDDED_STDLIB_ARCHIVER_FOR_NON_DARWIN_PLATFORMS_UNDER_MACOS to be able to pick up a different value at next run.")
    unset(SWIFT_EMBEDDED_STDLIB_ARCHIVER_FOR_NON_DARWIN_PLATFORMS_UNDER_MACOS CACHE)
  endif()
endif()

option(SWIFT_EMBEDDED_STDLIB_BUILD_EXTRA_TARGET_TRIPLES_ONLY
       "Whether to skip building the Embedded Swift triples hardcoded in the build system"
       FALSE)

if((NOT SWIFT_HOST_VARIANT STREQUAL "macosx") AND
  (NOT SWIFT_HOST_VARIANT STREQUAL "linux") AND
  (NOT SWIFT_HOST_VARIANT STREQUAL "wasi") AND
  (NOT SWIFT_HOST_VARIANT STREQUAL "emscripten") AND
  (NOT SWIFT_HOST_VARIANT STREQUAL "windows"))
  set(SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB FALSE)
elseif(BOOTSTRAPPING_MODE STREQUAL "OFF")
  set(SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB FALSE)
endif()

if(SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB)
  add_custom_target(embedded-libraries ALL)
endif()

set(EMBEDDED_STDLIB_TARGET_TRIPLES)

set(SWIFT_EMBEDDED_WASI_TRIPLES)
if(SWIFT_WASI_SYSROOT_PATH)
  set(SWIFT_EMBEDDED_WASI_TRIPLE "${SWIFT_SDK_WASI_ARCH_wasm32_TRIPLE}")
  if(NOT SWIFT_EMBEDDED_WASI_TRIPLE)
    swift_wasi_target_triple(SWIFT_EMBEDDED_WASI_TRIPLE)
  endif()
  list(APPEND SWIFT_EMBEDDED_WASI_TRIPLES "${SWIFT_EMBEDDED_WASI_TRIPLE}")
endif()
if(SWIFT_WASIP3_SYSROOT_PATH)
  list(APPEND SWIFT_EMBEDDED_WASI_TRIPLES "wasm32-unknown-wasip3")
endif()

if(SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB_CROSS_COMPILING)
  foreach(triple IN LISTS SWIFT_EMBEDDED_WASI_TRIPLES)
    list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
      "wasm32    ${triple}    ${triple}"
    )
  endforeach()

  if(SWIFT_EMSCRIPTEN_SYSROOT_PATH)
    list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
      "wasm32    wasm32-unknown-emscripten    wasm32-unknown-emscripten"
    )
  endif()

  # Freestanding Wasm triples require no sysroot; they are always buildable
  # whenever LLVM can target WebAssembly, regardless of which (if any)
  # Wasm-hosted SDK sysroot is configured above.
  if("WebAssembly" IN_LIST LLVM_TARGETS_TO_BUILD)
    list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
      "wasm32    wasm32-unknown-none-wasm    wasm32-unknown-none-wasm"
      "wasm64    wasm64-unknown-none-wasm    wasm64-unknown-none-wasm"
    )
  endif()

  if(NOT SWIFT_EMBEDDED_WASI_TRIPLES AND NOT SWIFT_EMSCRIPTEN_SYSROOT_PATH)
    if("ARM" IN_LIST LLVM_TARGETS_TO_BUILD)
      list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
        # arch    module_name               target triple
        "armv6    armv6-apple-none-macho    armv6-apple-none-macho"
        "armv6m   armv6m-apple-none-macho   armv6m-apple-none-macho"
        "armv7    armv7-apple-none-macho    armv7-apple-none-macho"
        "armv7m   armv7m-apple-none-macho   armv7m-apple-none-macho"
        "armv7em  armv7em-apple-none-macho  armv7em-apple-none-macho"
        "armv8m.main   armv8m.main-apple-none-macho   armv8m.main-apple-none-macho"
        "armv8.1m.main armv8.1m.main-apple-none-macho armv8.1m.main-apple-none-macho"
      )
    endif()
    if("AArch64" IN_LIST LLVM_TARGETS_TO_BUILD)
      list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
        "arm64    arm64-apple-none-macho    arm64-apple-none-macho"
        "arm64e   arm64e-apple-none-macho   arm64e-apple-none-macho"
        "arm64    arm64-apple-ios           arm64-apple-ios18"
        "arm64e   arm64e-apple-ios          arm64e-apple-ios18"
      )
    endif()

    # the following are all ELF targets
    if("ARM" IN_LIST LLVM_TARGETS_TO_BUILD)
      list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
        "armv4t   armv4t-none-none-eabi     armv4t-none-none-eabi"
        "armv5te  armv5te-none-none-eabi    armv5te-none-none-eabi"
        "armv6    armv6-none-none-eabi      armv6-none-none-eabi"
        "armv6m   armv6m-none-none-eabi     armv6m-none-none-eabi"
        "armv7    armv7-none-none-eabi      armv7-none-none-eabi"
        "armv7em  armv7em-none-none-eabi    armv7em-none-none-eabi"
        "armv8m.main  armv8m.main-none-none-eabi    armv8m.main-none-none-eabi"
        "armv8.1m.main  armv8.1m.main-none-none-eabi    armv8.1m.main-none-none-eabi"
      )
    endif()
    if("AArch64" IN_LIST LLVM_TARGETS_TO_BUILD)
      list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
        "aarch64  aarch64-none-none-elf     aarch64-none-none-elf"
      )
    endif()
    if("RISCV" IN_LIST LLVM_TARGETS_TO_BUILD)
      list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
        "riscv32  riscv32-none-none-eabi    riscv32-none-none-eabi"
        "riscv64  riscv64-none-none-eabi    riscv64-none-none-eabi"
      )
    endif()
    if("X86" IN_LIST LLVM_TARGETS_TO_BUILD)
      list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
        "i686    i686-unknown-none-elf       i686-unknown-none-elf"
        "x86_64  x86_64-unknown-none-elf     x86_64-unknown-none-elf"
      )
    endif()

    if("AVR" IN_LIST LLVM_TARGETS_TO_BUILD)
      list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
        "avr  avr-none-none-elf    avr-none-none-elf"
      )
    endif()
  endif()
endif()

if(SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB
   AND NOT SWIFT_EMBEDDED_WASI_TRIPLES
   AND NOT SWIFT_EMSCRIPTEN_SYSROOT_PATH)
  if (SWIFT_HOST_VARIANT STREQUAL "linux")
    list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
      "${SWIFT_HOST_VARIANT_ARCH} ${SWIFT_HOST_VARIANT_ARCH}-unknown-linux-gnu ${SWIFT_HOST_VARIANT_ARCH}-unknown-linux-gnu"
      # In practice this expands to either:
      # "x86_64   x86_64-unknown-linux-gnu  x86_64-unknown-linux-gnu"
      # "aarch64  aarch64-unknown-linux-gnu aarch64-unknown-linux-gnu"
    )
  elseif (SWIFT_HOST_VARIANT STREQUAL "macosx")
    list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
      "x86_64   x86_64-apple-macos        x86_64-apple-macos14"
      "arm64    arm64-apple-macos         arm64-apple-macos14"
      "arm64e   arm64e-apple-macos        arm64e-apple-macos14"
    )
    if(SWIFT_ENABLE_MACCATALYST)
      list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
        "x86_64   x86_64-apple-ios-macabi  x86_64-apple-ios18-macabi"
        "arm64    arm64-apple-ios-macabi   arm64-apple-ios18-macabi"
        "arm64e   arm64e-apple-ios-macabi  arm64e-apple-ios18-macabi"
      )
    endif()
  elseif (SWIFT_HOST_VARIANT STREQUAL "windows")
    list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
      # Without specifying the `windows` component LLVM refuses to
      # generate valid COFF object files.
      "i686    i686-unknown-windows-msvc   i686-unknown-windows-msvc"
      "x86_64  x86_64-unknown-windows-msvc x86_64-unknown-windows-msvc"
    )
  endif()
endif()

if(SWIFT_EMBEDDED_STDLIB_EXTRA_TARGET_TRIPLES 
   AND SWIFT_EMBEDDED_STDLIB_BUILD_EXTRA_TARGET_TRIPLES_ONLY)
  set(EMBEDDED_STDLIB_TARGET_TRIPLES "")
endif()

foreach(triple ${SWIFT_EMBEDDED_STDLIB_EXTRA_TARGET_TRIPLES})
  if(triple STREQUAL "")
    continue()
  endif()

  string(REGEX REPLACE "-" ";" list "${triple}")
  list(GET list 0 arch)
  list(GET list 1 vendor)
  list(GET list 2 os)
  string(REGEX REPLACE "[0-9]+(\\.[0-9]+)+" "" mod "${triple}")

  list(FILTER EMBEDDED_STDLIB_TARGET_TRIPLES EXCLUDE REGEX " ${mod} ")

  list(APPEND EMBEDDED_STDLIB_TARGET_TRIPLES
    "${arch} ${mod} ${triple}"
  )
endforeach()

if(SWIFT_EMBEDDED_STDLIB_SDKS_FOR_TARGET_TRIPLES)
  message(WARNING "Configuring SDKs using content of SWIFT_EMBEDDED_STDLIB_SDKS_FOR_TARGET_TRIPLES \
    Setting directly SWIFT_SDK_embedded_ARCH_\$\{ARCH\}_PATH will not work")
  foreach(triple_configuration ${SWIFT_EMBEDDED_STDLIB_SDKS_FOR_TARGET_TRIPLES})
    if(triple_configuration STREQUAL "")
      continue()
    endif()

    # Line format: <triple>[@<path to SDK>]
    string(REPLACE "@" ";" triple_configuration_list "${triple_configuration}")
    list(LENGTH triple_configuration_list triple_configuration_list_length)
    if(triple_configuration_list_length GREATER_EQUAL 2)
      list(GET triple_configuration_list 0 triple)
      list(GET triple_configuration_list 1 sdk_path)
      set(EMBEDDED_STDLIB_SDK_FOR_${triple} "${sdk_path}")
    endif()
  endforeach()
endif()

if(SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB)
  set(EMBEDDED_STDLIB_TARGET_TRIPLES
    "${EMBEDDED_STDLIB_TARGET_TRIPLES}" PARENT_SCOPE)

  get_threading_package(EMBEDDED "embedded" SWIFT_SDK_embedded_THREADING_PACKAGE)

  set(triples)
  foreach(entry ${EMBEDDED_STDLIB_TARGET_TRIPLES})
    string(REGEX REPLACE "[ \t]+" ";" list "${entry}")
    list(GET list 2 triple)
    list(APPEND triples ${triple})
  endforeach()

  message(STATUS "Building Embedded Swift standard libraries for targets: ${triples}")
  message(STATUS "")
endif()

if(SWIFT_ENABLE_EXPERIMENTAL_CXX_INTEROP)
  add_subdirectory(Cxx)
else()
  # SwiftCompilerSources rely on C++ interop, specifically on being able to
  # import the C++ standard library into Swift. On Linux, this is only possible
  # when using the modulemap that Swift provides for libstdc++. Make sure we
  # include the libstdc++ modulemap into the build even when not building
  # C++ interop modules.
  add_subdirectory(Cxx/libstdcxx)
endif()

# Directory containing the freshly-built compiler plugins (SwiftMacros, etc.).
# Stdlib modules that use a compiler-plugin macro -- e.g. `@DebugDescription`,
# or `_SwiftifyImport` synthesized from Clang bounds-safety annotations in a
# bridging header -- must pass this via `-plugin-path` so the compiler uses the
# just-built plugin instead of falling back to a stale one from the host
# toolchain. Computed once here and inherited by the stdlib subdirectories
# below (core, EmbeddedPlatform, Synchronization, ...).
if("${SWIFT_NATIVE_SWIFT_TOOLS_PATH}" STREQUAL "")
  set(SWIFT_HOST_PLUGINS_DIR "${CMAKE_BINARY_DIR}/lib/swift/host/plugins")
else()
  set(SWIFT_HOST_PLUGINS_DIR "${SWIFT_NATIVE_SWIFT_TOOLS_PATH}/../lib/swift/host/plugins")
endif()

if(SWIFT_BUILD_STDLIB)
  # These must be kept in dependency order so that any referenced targets
  # exist at the time we look for them in add_swift_*.
  if(SWIFT_BUILD_SWIFT_DIRECT_RUNTIME)
    add_subdirectory(SwiftDirectRuntime)
  endif()

  add_subdirectory(runtime)
  add_subdirectory(stubs)
  add_subdirectory(core)
  add_subdirectory(SwiftOnoneSupport)
  add_subdirectory(EmbeddedPlatform)

  if(SWIFT_BUILD_CLANG_OVERLAYS OR SWIFT_BUILD_TEST_SUPPORT_MODULES)
    add_subdirectory(ClangOverlays)
  endif()

  if(SWIFT_ENABLE_EXPERIMENTAL_CONCURRENCY)
    add_subdirectory(Concurrency)
  endif()

  if(SWIFT_ENABLE_EXPERIMENTAL_STRING_PROCESSING)
    add_subdirectory(RegexParser)
    add_subdirectory(StringProcessing)
    add_subdirectory(RegexBuilder)
  endif()
endif()

if(SWIFT_BUILD_STDLIB AND NOT SWIFT_STDLIB_BUILD_ONLY_CORE_MODULES)
  # In some internal Apple configurations we have the need
  # to build Core and Onone separately from the rest
  # of the stdlib
  if(SWIFT_ENABLE_EXPERIMENTAL_DIFFERENTIABLE_PROGRAMMING)
    add_subdirectory(Differentiation)
  endif()

  if(SWIFT_ENABLE_EXPERIMENTAL_DISTRIBUTED)
    add_subdirectory(Distributed)
  endif()

  if(SWIFT_ENABLE_EXPERIMENTAL_OBSERVATION)
    add_subdirectory(Observation)
  endif()

  if(SWIFT_ENABLE_RUNTIME_MODULE)
    add_subdirectory(RuntimeModule)
  endif()

  if(SWIFT_ENABLE_SYNCHRONIZATION)
    add_subdirectory(Synchronization)
  endif()

  if(SWIFT_ENABLE_VOLATILE)
    add_subdirectory(Volatile)
  endif()

  if(SWIFT_ENABLE_PLATFORM_EXECUTORS)
    if(SWIFT_ENABLE_PLATFORM_EXECUTORS_IMPLEMENTATIONS)
      add_subdirectory(_PlatformExecutorsCollections)
      add_subdirectory(PlatformExecutors)
      if(SWIFT_ENABLE_ASYNC_IO)
        # swift-system is only needed for the `ExperimentalIOUring` trait of
        # the package.
        if(SWIFT_ENABLE_EXPERIMENTAL_PLATFORM_EXECUTORS_IO_URING)
          add_subdirectory(_PlatformExecutorsSystem)
        endif()
        add_subdirectory(AsyncIO)
      endif()
      if(SWIFT_ENABLE_DEFAULT_EXECUTORS_MODULE)
        # The module that picks the default executors of the platform. It
        # depends on `AsyncIO` when that is built.
        add_subdirectory(_DefaultExecutors)
      endif()
    endif()
  endif()
endif()

if(SWIFT_BUILD_REMOTE_MIRROR)
  add_subdirectory(RemoteInspection)
  add_subdirectory(SwiftRemoteMirror)
endif()

if(SWIFT_BUILD_SDK_OVERLAY OR (SWIFT_BUILD_TEST_SUPPORT_MODULES AND SWIFT_BUILD_DYNAMIC_SDK_OVERLAY_default))
  add_subdirectory(Platform)
endif()

if(SWIFT_BUILD_SDK_OVERLAY)
  # On Apple platforms, we aren't building any overlays. Instead, we're picking them up from the SDK.

  if(WINDOWS IN_LIST SWIFT_SDKS)
    add_subdirectory(Windows)
  endif()
endif()

if(SWIFT_BUILD_LIBEXEC)
add_subdirectory(libexec)
endif()
