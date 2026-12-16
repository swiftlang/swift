// RUN: not %target-swift-frontend -cxx-interoperability-mode=default -I %S/Inputs %s -emit-ir -o /dev/null 2>&1 | %FileCheck %s
//
// Swift functions called from C++, such as closures passed to C++ as function
// pointers, cannot take or return a trivial_abi class by value yet.

import TrivialAbiAttribute

func handle(_ pair: TrivialABIPair) {}

public func passCallbacksToCxx() {
  takePairCallback { pair in _ = pair.first }
  takePairProducer { TrivialABIPair(1, 2) }
  takePairCallback(handle)
}

// CHECK-COUNT-3: error: a Swift function called from C or C++ cannot yet take or return 'TrivialABIPair' by value, because C++ passes it in registers on this target
// CHECK-NOT: error:
