// RUN: %empty-directory(%t)

// RUN: %target-swift-emit-module-interface(%t/CoreVegetable.swiftinterface) %S/Inputs/CoreVegetable.swift -target %target-swift-5.1-abi-triple
// RUN: %target-swift-typecheck-module-from-interface(%t/CoreVegetable.swiftinterface)
// RUN: %target-swift-emit-module-interface(%t/CoreChef.swiftinterface) %s -module-name CoreChef -I %t -target %target-swift-5.1-abi-triple -DLIB
// RUN: %target-swift-typecheck-module-from-interface(%t/CoreChef.swiftinterface) -module-name CoreChef -I %t -target %target-swift-5.1-abi-triple

// Also build with -g to exercise debug info round tripping. The opaque result
// type of VegetableGarden.harvest is mangled with the module name CoreSoup.
// Reconstructing it finds VegetableGarden in the module being compiled
// (CoreVegetable), in an imported module (from CoreChef), and in a module that
// is re-exported by the module being compiled, which is named CoreSoup.
// RUN: %target-swift-frontend -emit-ir -g -enable-round-trip-debug-types %S/Inputs/CoreVegetable.swift -module-name CoreVegetable -target %target-swift-5.1-abi-triple -o /dev/null
// RUN: %target-swift-frontend -emit-ir -g -enable-round-trip-debug-types %s -I %t -target %target-swift-5.1-abi-triple -o /dev/null
// RUN: %target-swift-frontend -emit-ir -g -enable-round-trip-debug-types %S/Inputs/CoreSoup.swift -module-name CoreSoup -I %t -target %target-swift-5.1-abi-triple -o /dev/null

// Do the same with binary modules that aren't built from interfaces. The
// modules record the names of the modules that their decls were originally
// defined in. Basket.Croutons is mangled with the module name CoreSoup too, but
// it must not be found in CoreVegetable, which the client imports first.
// RUN: %empty-directory(%t/binary)
// RUN: %target-swift-frontend -emit-module %S/Inputs/CoreVegetable.swift -module-name CoreVegetable -target %target-swift-5.1-abi-triple -o %t/binary/CoreVegetable.swiftmodule
// RUN: %target-swift-frontend -emit-module %S/Inputs/CoreSoup.swift -module-name CoreSoup -I %t/binary -target %target-swift-5.1-abi-triple -o %t/binary/CoreSoup.swiftmodule
// RUN: %llvm-bcanalyzer -dump %t/binary/CoreVegetable.swiftmodule | %FileCheck %s --check-prefix=VEGETABLE-RECORD
// RUN: %llvm-bcanalyzer -dump %t/binary/CoreSoup.swiftmodule | %FileCheck %s --check-prefix=SOUP-RECORD
// RUN: %target-swift-frontend -emit-ir -g -enable-round-trip-debug-types %S/Inputs/CoreDiner.swift -module-name CoreDiner -I %t/binary -target %target-swift-5.1-abi-triple -o /dev/null

// VEGETABLE-RECORD: <ORIGINALLY_DEFINED_IN_MODULE_NAME {{.*}}/> blob data = 'CoreSoup'
// VEGETABLE-RECORD-NOT: <ORIGINALLY_DEFINED_IN_MODULE_NAME
// SOUP-RECORD-NOT: <ORIGINALLY_DEFINED_IN_MODULE_NAME

// RUN: %FileCheck %s --check-prefix=CHEF < %t/CoreChef.swiftinterface
// RUN: %FileCheck %s --check-prefix=VEGETABLE < %t/CoreVegetable.swiftinterface

// REQUIRES: OS=macosx
import CoreVegetable

public protocol Soup {}

public struct VegetableSoup : Soup {}

public protocol Chef {
  associatedtype Food

  func cookSoup(_: Vegetable) -> Food
}

public struct SoupChef : Chef {
  public func cookSoup(_: Vegetable) -> some Soup { VegetableSoup() }
}

// CHEF-LABEL: public typealias Food = @_opaqueReturnTypeOf("$s8CoreChef04SoupB0V04cookC0yQr0aC09VegetableVF", 0) __

// The opaque result type of a decl with @_originallyDefinedIn is mangled with
// the original module's name.
// VEGETABLE-LABEL: public struct VegetableGarden : CoreVegetable::Garden {
// VEGETABLE: public typealias Produce = @_opaqueReturnTypeOf("$s8CoreSoup15VegetableGardenV7harvestQrvp", 0) __

public func gatherHarvest() {
  let harvest = VegetableGarden().harvest
  _ = harvest
}
