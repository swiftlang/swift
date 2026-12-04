// RUN: %target-run-simple-swift(-Xfrontend -disable-availability-checking -Xfrontend -plugin-path -Xfrontend %swift-plugin-dir) | %FileCheck %s
// RUN: %target-run-simple-swift(-Xfrontend -disable-availability-checking -Xfrontend -plugin-path -Xfrontend %swift-plugin-dir -Xfrontend -enable-sil-opaque-values) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -disable-availability-checking -Xfrontend -plugin-path -Xfrontend %swift-plugin-dir -Xfrontend -enable-sil-opaque-values) | %FileCheck %s

// REQUIRES: swift_swift_parser, executable_test
// REQUIRES: observation

// `@Observable` gives every tracked property an init accessor,
// `@storageRestrictions(initializes: _name) init(initialValue) { ... }`, so
// every `@Observable` class exercises init accessors.

import Observation

@Observable
final class Model {
  var name = "initial"
  var count: Int
  var tags: [String] = []

  init(count: Int) {
    self.count = count
  }
}

@Observable
final class GenericModel<Value> {
  var value: Value

  init(value: Value) {
    self.value = value
  }
}

let model = Model(count: 1)
withObservationTracking {
  _ = model.count
} onChange: {
  print("count will change")
}
model.count += 1
print("model", model.name, model.count, model.tags)
// CHECK:      count will change
// CHECK-NEXT: model initial 2 []

let generic = GenericModel(value: "v")
generic.value = "w"
print("generic", generic.value)
// CHECK-NEXT: generic w
