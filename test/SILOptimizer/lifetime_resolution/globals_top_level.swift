// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -verify %s -o /dev/null

// In script mode, top-level code allocates and initializes its globals, which start out
// uninitialized there, rather than already initialized as in any other function.

struct NC: ~Copyable {
  var k = 0
}

func consume(_ v: consuming NC) {} // expected-note {{consider making this parameter 'borrowing' if 'consume' does not need ownership of it}}
func borrow(_ v: borrowing NC) {}
func something() {}

var consumedTwice = NC() // expected-note {{'consumedTwice' declared here with noncopyable type 'NC'}}
consume(consumedTwice) // expected-error {{missing reinitialization of global variable 'consumedTwice' after consume while accessing memory}}
consume(consumedTwice) // expected-error {{missing reinitialization of global variable 'consumedTwice' after consume while accessing memory}}

// Others may observe the global between the two accesses.
var reassigned = NC() // expected-note {{'reassigned' declared here with noncopyable type 'NC'}}
consume(reassigned) // expected-error {{missing reinitialization of global variable 'reassigned' after consume while accessing memory}}
something()
reassigned = NC()

let immutable = NC() // expected-note {{'immutable' declared here with noncopyable type 'NC'}}
consume(immutable) // expected-error {{'immutable' is borrowed and cannot be consumed}}

var used = NC() // expected-note {{'used' declared here with noncopyable type 'NC'}}
borrow(used)
used.k += 1
used = NC()
borrow(immutable)
consume(used) // expected-error {{missing reinitialization of global variable 'used' after consume while accessing memory}}

func usesGlobals() {
  borrow(used)
  used = NC()
}
usesGlobals()

// A trivial global is only checked where it's allocated, since it can't otherwise be uninitialized.
var trivialUsedBeforeInit: Int // expected-note {{variable defined here}}
print(trivialUsedBeforeInit) // expected-error {{variable 'trivialUsedBeforeInit' used before being initialized}}
trivialUsedBeforeInit = 1

let trivialInitTwice: Int // expected-note {{change 'let' to 'var' to make it mutable}}
trivialInitTwice = 1
trivialInitTwice = 2 // expected-error {{immutable value 'trivialInitTwice' may only be initialized once}}

var trivialInitOnSomePaths: Int // expected-note {{variable defined here}}
if Bool.random() { trivialInitOnSomePaths = 1 }
print(trivialInitOnSomePaths) // expected-error {{variable 'trivialInitOnSomePaths' used before being initialized}}

var trivialInitOnAllPaths: Int
if Bool.random() { trivialInitOnAllPaths = 1 } else { trivialInitOnAllPaths = 2 }
print(trivialInitOnAllPaths)
