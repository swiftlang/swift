// RUN: %target-run-simple-swift

// REQUIRES: executable_test

import StdlibUnittest

var packIter = TestSuite("PackIteration")

packIter.test("break") {
  func breakTest<each T: Hashable>(_ ts: (repeat (each T)?)) -> [AnyHashable] {
    var result: [AnyHashable] = []

    for t in repeat each ts {
      if let t {
        result.append(t)
      } else {
	    break
      }
    }

    return result
  }

  let results = breakTest((0, "hello", nil as Bool?, 3.14))
  expectEqual(results, [0, "hello"] as [AnyHashable])
}

packIter.test("break") {
  func continueTest<each T: Hashable>(_ ts: (repeat (each T)?)) -> [AnyHashable] {
    var result: [AnyHashable] = []

    for t in repeat each ts {
      if let t {
        result.append(t)
      } else {
	    continue
      }
    }

    return result
  }

  let results = continueTest((0, "hello", nil as Bool?, 3.14))
  expectEqual(results, [0, "hello", 3.14] as [AnyHashable])
}

packIter.test("element conversion") {
  func erase<each T>(_ values: repeat each T) -> [Any] {
    var result: [Any] = []
    for value: Any in repeat each values {
      result.append(value)
    }
    return result
  }

  let values = erase(42, "hi")
  expectEqual(2, values.count)
  expectEqual(42, values[0] as? Int)
  expectEqual("hi", values[1] as? String)
  expectTrue(erase().isEmpty)
}

packIter.test("partial tuple conversion") {
  func pairs<each T>(_ values: repeat each T) -> [String] {
    var result: [String] = []
    for (a, b): (Any, _) in repeat (each values, each values) {
      result.append("\(a) \(b)")
    }
    return result
  }

  expectEqual(["42 42", "hi hi"], pairs(42, "hi"))
}

runAllTests()