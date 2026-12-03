//===--- DefaultExecutors.swift - Default executors of the platform -------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#if os(Windows) || os(Linux) || os(Android) || os(FreeBSD)
// A `public import` that isn't `@_exported`: a program that loads this module
// doesn't see the names of `PlatformExecutors` unless it imports it too.
@_spi(ExperimentalCustomExecutors) public import PlatformExecutors
#if ExperimentalIO
// For the default operation scheduler that this module will provide. Until it
// does, nothing in its interface uses `AsyncIO`, so the import is internal.
internal import AsyncIO
#endif

/// The main and default executors of this platform.
///
/// The executors come from `PlatformExecutors` and are platform specific:
/// - Win32 executors on Windows,
/// - a pthreads based executor on Linux, Android and FreeBSD.
///
/// With the experimental I/O, the module depends on `AsyncIO` too, for the
/// default operation scheduler that it will provide.
///
/// SILGen installs them at the `async` entry point of a program that loads
/// this module, unless the program declares its own `DefaultExecutorFactory`.
@available(SwiftStdlib 6.5, *)
@_spi(ExperimentalCustomExecutors)
public typealias DefaultPlatformExecutorsFactory = PlatformExecutors.PlatformExecutorFactory
#else
@_spi(ExperimentalCustomExecutors) public import _Concurrency

/// The cooperative executor of `_Concurrency`, on the platforms where it's the
/// default executor.
@available(SwiftStdlib 6.5, *)
@_spi(ExperimentalCustomExecutors)
public typealias DefaultPlatformExecutorsFactory = _Concurrency.PlatformExecutorFactory
#endif
