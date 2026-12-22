// RUN: %target-typecheck-verify-swift

// REQUIRES: concurrency
// REQUIRES: platform_executors

// `_SwiftPlatformExecutors` is compiled with
// `-allowable-client _SwiftConcurrencyDefaultExecutors`, so user modules
// cannot import it directly.
import _SwiftPlatformExecutors // expected-error {{module '_SwiftPlatformExecutors' is not accessible from module}}
