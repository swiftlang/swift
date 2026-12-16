// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-emit-sil -I %t/Inputs -cxx-interoperability-mode=default %t/test.swift | %FileCheck %s

// REQUIRES: objc_interop

// C++ passes all of these classes in registers. Classes that are non-trivial
// only because of ObjC ARC fields, including in arrays and fields of class
// type, are loadable in Swift. Classes that are also non-trivial for another
// reason are address-only. So are classes with ARC fields in a base class,
// because base class fields are not stored properties in Swift.

//--- Inputs/header.h

#import <Foundation/Foundation.h>

struct StrongArray {
  NSObject *_Nullable objects[2];
};

struct StrongBase {
  NSObject *_Nullable object;
};

struct HasStrongBaseMember {
  StrongBase member;
};

struct DerivesFromStrongBase : StrongBase {
  int value;
};

struct HasDerivesFromStrongBaseMember {
  DerivesFromStrongBase member;
};

struct __attribute__((trivial_abi)) TrivialABIStrong {
  NSObject *_Nullable object;
  ~TrivialABIStrong() {}
};

struct HasTrivialABIStrongMember {
  TrivialABIStrong member;
};

inline void takeStrongArray(StrongArray) {}
inline void takeHasStrongBaseMember(HasStrongBaseMember) {}
inline void takeDerivesFromStrongBase(DerivesFromStrongBase) {}
inline void takeHasDerivesFromStrongBaseMember(HasDerivesFromStrongBaseMember) {}
inline void takeTrivialABIStrong(TrivialABIStrong) {}
inline void takeHasTrivialABIStrongMember(HasTrivialABIStrongMember) {}

//--- Inputs/module.modulemap

module ARCFields {
  header "header.h"
  requires cplusplus
  export *
}

//--- test.swift

import ARCFields

func test() {
  takeStrongArray(StrongArray())
  takeHasStrongBaseMember(HasStrongBaseMember())
  takeDerivesFromStrongBase(DerivesFromStrongBase())
  takeHasDerivesFromStrongBaseMember(HasDerivesFromStrongBaseMember())
  takeTrivialABIStrong(TrivialABIStrong())
  takeHasTrivialABIStrongMember(HasTrivialABIStrongMember())
}

// CHECK-LABEL: sil hidden @$s4testAAyyF
// CHECK: function_ref @{{.*}}takeStrongArray{{.*}} : $@convention(c) (@owned StrongArray) -> ()
// CHECK: function_ref @{{.*}}takeHasStrongBaseMember{{.*}} : $@convention(c) (@owned HasStrongBaseMember) -> ()
// CHECK: function_ref @{{.*}}takeDerivesFromStrongBase{{.*}} : $@convention(c) (@in DerivesFromStrongBase) -> ()
// CHECK: function_ref @{{.*}}takeHasDerivesFromStrongBaseMember{{.*}} : $@convention(c) (@in HasDerivesFromStrongBaseMember) -> ()
// CHECK: function_ref @{{.*}}takeTrivialABIStrong{{.*}} : $@convention(c) (@in TrivialABIStrong) -> ()
// CHECK: function_ref @{{.*}}takeHasTrivialABIStrongMember{{.*}} : $@convention(c) (@in HasTrivialABIStrongMember) -> ()
