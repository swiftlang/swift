// RUN: %target-typecheck-verify-swift -swift-version 6 -verify-additional-prefix swift6-
// RUN: %if swift_future %{ %target-typecheck-verify-swift -swift-version future -verify-additional-prefix future- %}
// RUN: %if swift_feature_OnceFunctions %{ %target-typecheck-verify-swift -swift-version 6 -enable-experimental-feature OnceFunctions -D ONCE_FUNCTIONS -verify-additional-prefix swift6- -verify-additional-prefix once- %}

// A non-escaping function value doesn't own the context of its closure, so a
// variable that holds one must be a 'let': reassigning the variable can release
// a context that's still in use.

func makeClosure() -> () -> Void { {} }

func chained(_ closure: () -> Void) {
  var next = closure
  // expected-swift6-warning@-1 {{'next' must be declared with 'let' because it holds a non-escaping function; this will be an error in a future Swift language mode}}{{group-name=MutableNonEscapingFunction}}{{3-6=let}}
  // expected-future-error@-2 {{'next' must be declared with 'let' because it holds a non-escaping function}}{{3-6=let}}
  for i in 1...2 {
    let previous = next
    next = {
      print(i)
      previous()
    }
  }
  next()
}

func neverReassigned(_ f: () -> Void) {
  var copy = f
  // expected-swift6-warning@-1 {{'copy' must be declared with 'let' because it holds a non-escaping function; this will be an error in a future Swift language mode}}{{3-6=let}}
  // expected-future-error@-2 {{'copy' must be declared with 'let' because it holds a non-escaping function}}{{3-6=let}}
  copy()
}

func tuple(_ f: () -> Void, _ g: () -> Void) {
  var (a, b) = (f, g)
  // expected-swift6-warning@-1 {{'a' must be declared with 'let' because it holds a non-escaping function; this will be an error in a future Swift language mode}}
  // expected-swift6-warning@-2 {{'b' must be declared with 'let' because it holds a non-escaping function; this will be an error in a future Swift language mode}}
  // expected-future-error@-3 {{'a' must be declared with 'let' because it holds a non-escaping function}}
  // expected-future-error@-4 {{'b' must be declared with 'let' because it holds a non-escaping function}}
  (a, b) = (b, a)
  a()
  b()
}

func inClosure() {
  let closure = { (f: () -> Void) in
    var copy = f
    // expected-swift6-warning@-1 {{'copy' must be declared with 'let' because it holds a non-escaping function; this will be an error in a future Swift language mode}}
    // expected-future-error@-2 {{'copy' must be declared with 'let' because it holds a non-escaping function}}
    print("multi-statement")
    copy()
  }
  closure {}
}

func constant(_ f: () -> Void) {
  let copy = f
  copy()
}

// An escaping function owns its captures, so it can be stored in a 'var'. An
// `inout` function is escaping.

func escaping(_ f: @escaping () -> Void) {
  var copy = f
  copy = makeClosure()
  copy()
}

func reassignInout(_ f: inout () -> Void) {
  f = makeClosure()
}

func local() {
  var f = makeClosure()
  f = makeClosure()
  f()
}

func optional(_ f: @escaping () -> Void) {
  var copy: (() -> Void)? = f
  copy = nil
  copy?()
}

#if ONCE_FUNCTIONS

// For an exactly-once or at-most-once function, this is always an error.

func makeOnce() -> @once () -> Void { {} }
func makeAtMostOnce() -> @callable(once) () -> Void { {} }

func takeOnceHandler(_ handler: (@once () -> Void) -> Void) {}

// The type of a variable in a closure isn't known until the closure is solved.
func nonEscapingOnceVariableInClosure() {
  takeOnceHandler { (body: @once () -> Void) in
    var copy = body // expected-once-error {{'copy' must be declared with 'let' because it holds a non-escaping '@once' function}}{{5-8=let}}
    print("multi-statement")
    copy = makeOnce()
    copy()
  }
  takeOnceHandler { body in
    var copy = body // expected-once-error {{'copy' must be declared with 'let' because it holds a non-escaping '@once' function}}{{5-8=let}}
    print("multi-statement")
    copy()
  }
}

func reassignNonEscapingAtMostOnceVariable(_ body: @callable(once) () -> Void) {
  var copy = body // expected-once-error {{'copy' must be declared with 'let' because it holds a non-escaping '@callable(once)' function}}{{3-6=let}}
  copy = makeAtMostOnce()
  copy()
}

func neverReassignedNonEscapingAtMostOnceVariable(
  _ body: @callable(once) () -> Void
) {
  var copy = body // expected-once-error {{'copy' must be declared with 'let' because it holds a non-escaping '@callable(once)' function}}{{3-6=let}}
  copy()
}

func nonEscapingOnceConstant(_ body: @once () -> Void) {
  let copy = body
  copy()
}

// An escaping exactly-once or at-most-once function owns its captures, so it
// can be reassigned.

func reassignEscapingAtMostOnceVariable(
  _ body: @escaping @callable(once) () -> Void
) {
  var copy = body
  copy = makeAtMostOnce()
  copy()
}

func reassignLocalOnceVariable() {
  var f = makeOnce()
  f()
  f = makeOnce()
  f()
}

#endif
