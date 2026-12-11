func apply<T, U>(fn: (T) -> U, arg: T) -> U {
  return fn(arg)
}

// Tuple splat conversion:
// - the type of (+) is (Int, Int) -> (Int),
// - but apply() expects ((Int, Int)) -> (Int).
print(apply(fn: (+), arg: (1, 2)))
