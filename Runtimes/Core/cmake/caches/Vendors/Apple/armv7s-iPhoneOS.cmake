if(NOT DEFINED CMAKE_OSX_DEPLOYMENT_TARGET)
  message(SEND_ERROR "CMAKE_OSX_DEPLOYMENT_TARGET not defined")
endif()

set(CMAKE_C_COMPILER_TARGET "armv7s-apple-ios${CMAKE_OSX_DEPLOYMENT_TARGET}" CACHE STRING "")
set(CMAKE_CXX_COMPILER_TARGET "armv7s-apple-ios${CMAKE_OSX_DEPLOYMENT_TARGET}" CACHE STRING "")
set(CMAKE_Swift_COMPILER_TARGET "armv7s-apple-ios${CMAKE_OSX_DEPLOYMENT_TARGET}" CACHE STRING "")

set(SwiftCore_ARCH_SUBDIR armv7s CACHE STRING "")
set(SwiftCore_PLATFORM_SUBDIR iphoneos CACHE STRING "")

# These checks have to link, which fails with SDKs that no longer carry 32-bit
# link stubs. Every iOS release provides these functions.
set(SwiftCore_HAS_ASL YES CACHE INTERNAL "")
set(SwiftCore_HAS_DLADDR YES CACHE INTERNAL "")
set(SwiftCore_HAS_DLSYM YES CACHE INTERNAL "")

# 32-bit iOS never had Swift in the OS, so the runtime is always bundled.
set(SwiftCore_ENABLE_BUNDLED_RUNTIME_AVAILABILITY ON CACHE BOOL "")

# The driver otherwise gives Clang a target with the SDK's version, which Clang
# rejects for 32-bit iOS.
set(CMAKE_Swift_FLAGS "-disable-clang-target" CACHE STRING "")

include("${CMAKE_CURRENT_LIST_DIR}/apple-common.cmake")
