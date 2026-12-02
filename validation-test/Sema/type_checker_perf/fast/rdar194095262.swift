// RUN: %target-typecheck-verify-swift -solver-scope-threshold=1000
// REQUIRES: objc_interop

import SwiftUI

extension View {
    func onChangeNew<V: Equatable>(of value: V, _ action: @escaping (_ oldValue: V, _ newValue: V) async -> Void) -> some View { self }
    func onChangeNew<V: Equatable>(of value: V, _ action: @escaping () async -> Void) -> some View { self }

    // Remove this overload and the expression type-checks quickly.
    func onChangeNew<V: Equatable>(of value: V, perform action: @escaping (_ newValue: V) -> Void) -> some View { self }
}

struct ReproView: View {
    var x = 0
    var body: some View {
        Color.black
        .overlay { Color.clear }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
        .onChangeNew(of: x) { }
    }
}
