// RUN: %target-run-simple-swift(-Xlinker /HIGHENTROPYVA:NO -Xlinker /DYNAMICBASE:NO)
// REQUIRES: executable_test, OS=windows-msvc, CPU=x86_64
// UNSUPPORTED: use_os_stdlib, back_deployment_runtime

// Without high-entropy address randomization, Windows can allocate breadcrumbs
// below Int32.max. Such a pointer must not be mistaken for a cached UTF-16 count.

let units = Array(repeating: UInt16(0x00E9), count: 128)
var value = String(decoding: units, as: UTF16.self)
precondition(value.utf16.count == units.count)

// An interior UTF-16 offset populates the full breadcrumbs cache.
let midpoint = value.utf16.index(value.utf16.startIndex, offsetBy: 64)
precondition(value.utf16[midpoint] == units[64])
precondition(value.utf16.count == units.count)

value.append("x")
precondition(value.utf16.count == units.count + 1)
precondition(Array(value.utf16) == units + [0x0078])

// The test is only meaningful if the heap gives low addresses.
final class Probe {}
let probe = Probe()
let probeAddress = UInt(bitPattern: ObjectIdentifier(probe))
precondition(probeAddress <= UInt(Int32.max),
             "heap address is not low, this test does not exercise the bug")

// A native string without a precalculated UTF-16 count.
let utf8Units = Array(repeating: UInt8(ascii: "a"), count: 40)
let fromUTF8 = String(decoding: utf8Units, as: UTF8.self)
precondition(fromUTF8.utf16.count == utf8Units.count)

// A large one-crumb string: count, then interior index, then count again.
let big = Array(repeating: UInt16(0x00E9), count: 4096)
let bigValue = String(decoding: big, as: UTF16.self)
precondition(bigValue.utf16.count == big.count)
let bigMid = bigValue.utf16.index(bigValue.utf16.startIndex, offsetBy: 2048)
precondition(bigValue.utf16[bigMid] == big[2048])
precondition(bigValue.utf16.count == big.count)