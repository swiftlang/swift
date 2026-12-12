// Check that the SwiftPlatform headers of another toolchain on a system header
// search path don't conflict with this toolchain's SwiftPlatform module. This
// happens when another toolchain is installed to /usr, making its
// include/SwiftPlatform a subdirectory of /usr/include. If a module lookup
// fails, Clang loads the module maps in every subdirectory of each search
// path, so a module map in include/SwiftPlatform would redefine SwiftPlatform.
//
// Clang's Darwin driver disables that subdirectory search, so enable it
// explicitly to get the behavior of other platforms.

// RUN: %empty-directory(%t/usr/include)
// RUN: cp -R %test-resource-dir/../../include/SwiftPlatform %t/usr/include/
// RUN: %target-swift-frontend -typecheck -verify %s \
// RUN:   -Xcc -fmodulemap-allow-subdirectory-search \
// RUN:   -Xcc -isystem -Xcc %t/usr/include

// REQUIRES: embedded_stdlib
// REQUIRES: OS=macosx || OS=linux-gnu

import SwiftPlatform

// A module that doesn't exist, which makes Clang scan subdirectories of the
// search paths.
#if canImport(NoSuchModuleForSwiftPlatformTest)
#error("NoSuchModuleForSwiftPlatformTest should not exist")
#endif
