// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-interop-build-clangxx \
// RUN:   -c %S/Inputs/pimpl-shared-member.cpp \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/pimpl-shared-member.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature PimplMacro \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -module-name PimplNode \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/pimpl-shared-member.o \
// RUN:   %t/node.swift %t/main.swift \
// RUN:   -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature PimplMacro \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -module-name PimplNode \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/pimpl-shared-member.o \
// RUN:   %t/node.swift %t/main.swift \
// RUN:   -O \
// RUN:   -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out | %FileCheck %s
// REQUIRES: executable_test
// REQUIRES: stdlib_5_8_runtime
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_PimplMacro
// XFAIL: *

// A shared reference whose destructor frees the storage through an
// `@cxx @implementation` member, which retains and releases `self` at refcount
// zero and so deletes it again (rdar://191238075). The member also calls an
// opaque C++ function, so that -O keeps the retain and release.

//--- node.swift
import PimplSharedMember

@Pimpl("swiftStorage")
extension Node {
  var id: Int32 = 0
  var children: [Int] = []
}

extension Node {
  @cxx @implementation
  public func initStorage(_ id: CInt) { swiftStorage = Self.allocatePimpl(id: id) }

  @cxx @implementation
  public func destroyStorage() {
    noteDestroyed()
    Self.destroyPimpl(swiftStorage)
  }
}

//--- main.swift
import PimplSharedMember

do {
  let node = Node.create(1)
  node.children.append(5)
  let alias = node
  alias.id += 1
  shareInCxx(node, 3)
  print("id \(node.id), children \(node.children), storage \(node.hasStorage())")
  // CHECK: id 2, children [5], storage true
}
print("released")
// CHECK: released
