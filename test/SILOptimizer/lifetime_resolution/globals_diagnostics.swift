// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -verify %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -verify -parse-as-library %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -verify -parse-as-library \
// RUN:   -enforce-exclusivity=unchecked %s -o /dev/null

// Consumes of global variables, in script mode, which addresses globals with `global_addr`,
// and library mode, which calls the global's addressor. Without exclusivity checking, the
// accesses are unenforced, but others may still observe the global between them.

struct NC: ~Copyable {
  var k = 0
}

struct Pair: ~Copyable {
  var a = NC()
  var b = NC()
}

func consume(_ v: consuming NC) {} // expected-note 5{{consider making this parameter 'borrowing' if 'consume' does not need ownership of it}}
func consumeForCount(_ v: consuming NC) -> Int { v.k } // expected-note {{consider making this parameter 'borrowing' if 'consumeForCount' does not need ownership of it}}
func borrow(_ v: borrowing NC) {}
func something() {}

var globalNC = NC() // expected-note 3{{'globalNC' declared here with noncopyable type 'NC'}}
var globalPair = Pair() // expected-note {{'globalPair' declared here with noncopyable type 'Pair'}}
let globalLetNC = NC() // expected-note 2{{'globalLetNC' declared here with noncopyable type 'NC'}}
var globalArray = [1]

// In script mode, this initialization is top-level code; otherwise, it's the global's lazy initializer.
var globalCount = consumeForCount(globalNC) // expected-error {{missing reinitialization of global variable 'globalNC' after consume while accessing memory}}

func consumedTwice() {
  consume(globalNC) // expected-error {{missing reinitialization of global variable 'globalNC' after consume while accessing memory}}
  consume(globalNC) // expected-error {{missing reinitialization of global variable 'globalNC' after consume while accessing memory}}
}

// Others may observe the global between the two accesses.
func consumedThenReassigned() {
  consume(globalNC) // expected-error {{missing reinitialization of global variable 'globalNC' after consume while accessing memory}}
  something()
  globalNC = NC()
}

func partiallyConsumed() {
  consume(globalPair.a) // expected-error {{missing reinitialization of global variable 'globalPair.a' after consume while accessing memory}}
}

func letConsumed() {
  borrow(globalLetNC)
  consume(globalLetNC) // expected-error {{'globalLetNC' is borrowed and cannot be consumed}}
}

func letConsumedThenUsed() {
  consume(globalLetNC) // expected-error {{'globalLetNC' is borrowed and cannot be consumed}}
  borrow(globalLetNC)
}

// Without exclusivity checking, there's no access around this consume, only the function exit.
func copyableConsumed() {
  _ = consume globalArray // expected-error {{missing reinitialization of global variable 'globalArray' after consume}} // expected-note {{write 'copy globalArray' to keep 'globalArray' valid after this consume}}
}
