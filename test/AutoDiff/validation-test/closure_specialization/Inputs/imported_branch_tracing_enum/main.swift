import _Differentiation
import EnumLibrary

// A second primary file specializes the same imported VJP.
@differentiable(reverse, wrt: x)
public func clientOther(_ x: Float, _ flag: Bool) -> Float {
  importedBranch(x, Int(1), flag)
}

for flag in [true, false] {
  let integer = valueWithPullback(at: Float(3), of: { clientInt($0, flag) })
  let floating = valueWithPullback(at: Float(3), of: { clientDouble($0, flag) })
  let other = valueWithPullback(at: Float(3), of: { clientOther($0, flag) })
  precondition(integer.value == (flag ? 9 : 6))
  precondition(floating.value == (flag ? 9 : 6))
  precondition(other.value == (flag ? 9 : 6))
  for seed in [Float(1), 5, 2] {
    let expected = (flag ? 6 : 2) * seed
    precondition(integer.pullback(seed) == expected)
    precondition(floating.pullback(seed) == expected)
    precondition(other.pullback(seed) == expected)
  }
}
