// RUN: %target-swift-frontend -emit-sil -swift-version 6 -enable-sil-opaque-values \
// RUN:   -enable-experimental-feature AddressableParameters -parse-as-library -verify %s -o /dev/null

// REQUIRES: concurrency
// REQUIRES: swift_feature_AddressableParameters

// The address of an addressable argument is a value_to_address of the argument,
// which region analysis sees because AddressLowering runs after it.

func take<T>(_ x: borrowing @_addressable T) {}

func argument<T>(_ x: borrowing @_addressable T) {
  take(x)
}

func argumentAsync<T>(_ x: borrowing @_addressable T) async {
  take(x)
}
