var fns: [(String) -> String] = []

// Initialize the array
for _ in 0 ..< 100 {
  fns.append({ $0.lowercased() })
}

// Repeat this as many times as necessary
for _ in 0 ..< 1000 {
  for n in 0 ..< fns.count {
    let fn = fns[n]
    fns[n] = fn
  }
}
