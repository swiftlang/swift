//===----------------------------------------------------------------------===//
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

extension UniqueArray where Element: ~Copyable {
  @export(implementation)
  public func isTriviallyIdentical(to other: borrowing Self) -> Bool {
    _storage.isTriviallyIdentical(to: other._storage)
  }
}

extension UniqueArray: Equatable where Element: Equatable & ~Copyable {
  /// Returns a Boolean value that indicates whether two arrays contain the same
  /// elements in the same order.
  ///
  /// - Parameters:
  ///   - left: A unique array to compare.
  ///   - right: Another unique array to compare.
  @export(implementation)
  public static func ==(
    left: borrowing Self,
    right: borrowing Self
  ) -> Bool {
    left.span._elementsEqual(to: right.span)
  }
}
