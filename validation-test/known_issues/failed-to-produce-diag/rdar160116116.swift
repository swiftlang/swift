// rdar://160116116
// RUN: %target-typecheck-verify-swift

func bork() {
  let array = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
  let n = UInt32(3)

  for ndx in n..<array.count { // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
    print(ndx)
  }
}

func testMap(jobs: [Int], most: Int, maxDelta: UInt64) {
  let _: [Int] = jobs.indices.map { index in // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
    let delta = min(most - jobs[index], maxDelta)
    return Int(delta)
  }
}
