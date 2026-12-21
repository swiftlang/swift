// RUN: %target-swift-frontend -emit-ir %s -target %target-swift-6.2-abi-triple

// We let this run all the way to IRGen.

class C<let n: Int> {}

protocol P {
  func m()
}

func f1(e: any C<100> & P) {
  e.m()
}

func f2<let n: Int>(e: any C<n> & P) {
  e.m()
}

