// rdar://160116116
// RUN: %target-typecheck-verify-swift

func testMap(jobs: [Int], most: Int, maxDelta: UInt64) {
  let _: [Int] = jobs.indices.map { index in // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
    let delta = min(most - jobs[index], maxDelta)
    return Int(delta)
  }
}
