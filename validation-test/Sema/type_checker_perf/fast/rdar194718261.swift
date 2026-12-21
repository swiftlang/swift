// RUN: %target-typecheck-verify-swift -target arm64-apple-macos26 -solver-scope-threshold=100000
// RUN: %target-typecheck-verify-swift -target arm64-apple-macos26 -solver-scope-threshold=2000 -solver-enable-short-conversions -solver-enable-promote-supertypes

// REQUIRES: OS=macosx
// REQUIRES: CPU=arm64

import SwiftUI

struct SlowViewModifier: ViewModifier {
    var x: Result<Int, any Error>?
    var y: Int? { return nil }

    func body(content: Content) -> some View {
        content
            .onChange(of: y, initial: true) { _, isPresented in }
            .onChange(of: x.map { if case .success = $0 { true } else { false } } ?? false) { _, didSucceed in }
            .onChange(of: x.map { if case .success = $0 { true } else { false } } ?? false) { _, didSucceed in }
            .onChange(of: x.map { if case .success = $0 { true } else { false } } ?? false) { _, didSucceed in }
            .onChange(of: y) { _, count in }
            .onChange(of: y) { oldValue, newValue in }
            .onChange(of: x.map { if case .success = $0 { true } else { false } } ?? false) { _, didSucceed in }
            .onChange(of: x.map { if case .success = $0 { true } else { false } } ?? false) { _, didSucceed in }
            .onDisappear { }
    }
}
