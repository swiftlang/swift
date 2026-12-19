// RUN: %target-run-simple-swift(-target %target-swift-5.9-abi-triple)
// REQUIRES: executable_test

// Passing a stored tuple containing an expansion must preserve the whole
// argument, including any fixed components. Regression test for #66392.

@inline(never)
func identity<each T>(_ tuple: (repeat each T)) -> (repeat each T) {
  tuple
}

struct Box<each T> {
  let tuple: (repeat each T)
}

@inline(never)
func call<each T>(
  _ tuple: (repeat each T),
  _ body: ((repeat each T)) -> (repeat each T)
) -> (repeat each T) {
  let local = identity(tuple)
  let box = Box(tuple: local)
  return body(box.tuple)
}

@inline(never)
func forward<each T>(_ values: repeat each T) -> (repeat each T) {
  let tuple = (repeat each values)
  return call(tuple) { $0 }
}

let _: () = forward()
precondition(forward(42) == 42)
let pair: (Int, Bool) = forward((1, true))
precondition(pair == (1, true))
precondition(forward(42, "hello", true) == (42, "hello", true))

@inline(never)
func unpack<each T>(_ pair: (Int, (repeat each T))) -> (repeat each T) {
  precondition(pair.0 == 17)
  return pair.1
}

func nested<each T>(_ values: repeat each T) -> (repeat each T) {
  let pair = (17, (repeat each values))
  return unpack(pair)
}
precondition(nested("hello", 42) == ("hello", 42))

// The entire mixed tuple is passed to one owned pack parameter. Its cleanup
// must cover both the fixed and the expanded components in either order.
final class Token {}

@inline(never)
func leading<each T>(
  _ row: (Token, repeat each T)
) -> Box<Token, repeat each T> {
  Box<Token, repeat each T>(tuple: row)
}

@inline(never)
func trailing<each T>(
  _ row: (repeat each T, Token)
) -> Box<repeat each T, Token> {
  Box<repeat each T, Token>(tuple: row)
}

func checkLifetime() {
  weak var weakToken: Token?
  do {
    let token = Token()
    weakToken = token
    let a = leading((token, "first", token))
    let b = trailing((token, "last", token))
    precondition(a.tuple.0 === token && a.tuple.2 === token)
    precondition(b.tuple.0 === token && b.tuple.2 === token)
    precondition(a.tuple.1 == "first" && b.tuple.1 == "last")
  }
  precondition(weakToken == nil)
}
checkLifetime()

// Reabstract each function when passing the stored tuple to identity.
func functions<each T>(
  _ values: (repeat (each T) -> Int)
) -> (repeat (each T) -> Int) {
  identity(values)
}
let fs = functions(({ (n: Int) in n + 1 }, { (s: String) in s.count }))
precondition(fs.0(41) == 42 && fs.1("abc") == 3)
