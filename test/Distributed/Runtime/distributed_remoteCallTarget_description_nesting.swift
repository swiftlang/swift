// RUN: %target-run-simple-swift( -target %target-swift-5.7-abi-triple -parse-as-library) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed

// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

import Distributed

/// Mangled name of a struct `A` nested `depth` levels inside itself, with every
/// level's generic argument list bound at once. Demangling it rebuilds the
/// context chain with one recursive call per nesting level
func nestedTypeName(depth: Int) -> String {
  "$s4main" + String(repeating: "1AV", count: depth) + "y"
    + String(repeating: "_", count: depth - 1) + "G"
}

/// Mangled distributed-thunk name for `Greeter.generic5(a:b:c:d:)`
let generic5Name =
  "$s4main7GreeterC8generic51a1b1c1dyx_AA1SVyq_Gq0_q1_tYaKSeRzSERzSeR_SER_SeR0_SER0_SeR1_SER1_r2_lFTE"

@main
struct Main {
  static func main() {
    // A target identifier arrives from a remote peer, so it is untrusted. A name
    // nested past the demangler's limit must fall back to the raw identifier
    // instead of recursing until the stack is exhausted
    let deep = RemoteCallTarget(nestedTypeName(depth: 1_000_000))
    print("deep: \(deep.description.prefix(16))")
    // CHECK: deep: $s4main1AV1AV1AV

    // A type tree nested this deep fails to demangle too, rather than recursing
    // once per level while looking for the function's opaque return types
    let optionals = "$s4main1fyySi" + String(repeating: "Sg", count: 100_000) + "F"
    print("optionals: \(RemoteCallTarget(optionals).description.prefix(17))")
    // CHECK: optionals: $s4main1fyySiSgSg

    // A real target name is nested only a few levels and still pretty prints
    print("thunk: \(RemoteCallTarget(generic5Name))")
    // CHECK: thunk: main.Greeter.generic5(a:b:c:d:)
  }
}
