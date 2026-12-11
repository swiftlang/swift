// {"kind":"emit-silgen","original":"73620ea7","signature":"unknown"}
// This test crashes by overflowing the stack, set a suitable timeout to ensure it doesn't take too long.
// RUN: not %{python} %swift_src_root/test/Inputs/timeout.py 10 \
// RUN:             %target-swift-frontend -emit-silgen %s || \
// RUN: not --crash %target-swift-frontend -emit-silgen %s

// Since the test is slow, only run it for a single OS.
// REQUIRES: OS=macosx

struct a<b> {
  var c: [a<(b, () -> b)>]
}
