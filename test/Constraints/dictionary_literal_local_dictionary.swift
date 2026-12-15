// RUN: %target-typecheck-verify-swift

/// rdar://24025016 (Dictionary literals silently break in presence of class named Dictionary)

class Dictionary { }

func foo() {
  let literal = ["a": 1, "b": 2]
  let _: Swift.Dictionary<String, Int> = literal
}
