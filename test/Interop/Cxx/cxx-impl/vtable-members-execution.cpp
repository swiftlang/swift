// Swift implements the key functions, so it also has to define the implicit and
// instantiated functions the vtables name. Without them the program does not
// link.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clangxx \
// RUN:   -c %s \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/vtable-members-execution-main.o
// RUN: %target-interop-build-swift \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -module-name VtableMembersExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/vtable-members-execution-main.o \
// RUN:   %S/Inputs/vtable-members-execution.swift \
// RUN:   -o %t/vtable-members-execution
// RUN: %target-codesign %t/vtable-members-execution
// RUN: %target-run %t/vtable-members-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: stdlib_5_8_runtime
// REQUIRES: swift_feature_CxxImplementation

#include <stdio.h>

#include "vtable-members.h"

int destroyedBases = 0;

// Calls through these go through the vtable.
#define NOINLINE __attribute__((noinline))
NOINLINE static void destroy(DestructorBase *object) { delete object; }
NOINLINE static int callInherited(const TemplateBase<int> *object) {
  return object->inherited();
}
NOINLINE static int callCalls(const InlineCalls *object) {
  return object->calls();
}
NOINLINE static int callOverridden(const VirtualBaseUser<int> *object) {
  return object->overridden();
}
NOINLINE static void assign(DefaultedAssignment *to,
                            const DefaultedAssignment *from) {
  *to = *from;
}
NOINLINE static void assign(UsedAssignment *to, const UsedAssignment *from) {
  *to = *from;
}

int main() {
  auto *implicit = new ImplicitDestructor;
  printf("implicitKey=%d\n", implicit->implicitKey());
  destroy(implicit);
  printf("destroyed=%d\n", destroyedBases);
  // CHECK: implicitKey=1
  // CHECK-NEXT: destroyed=1

  auto *defaulted = new DefaultedDestructor;
  printf("defaultedKey=%d\n", defaulted->defaultedKey());
  destroy(defaulted);
  printf("destroyed=%d\n", destroyedBases);
  // CHECK-NEXT: defaultedKey=2
  // CHECK-NEXT: destroyed=2

  auto *reference = new ReferenceType;
  printf("referenceKey=%d\n", reference->referenceKey());
  destroy(reference);
  printf("destroyed=%d\n", destroyedBases);
  // CHECK-NEXT: referenceKey=3
  // CHECK-NEXT: destroyed=3

  TemplateDerived templateDerived;
  templateDerived.stored = 40;
  printf("templateKey=%d inherited=%d\n", templateDerived.templateKey(),
         callInherited(&templateDerived));
  // CHECK-NEXT: templateKey=4 inherited=40

  InlineCalls inlineCalls;
  inlineCalls.stored = 20;
  printf("inlineKey=%d calls=%d\n", inlineCalls.inlineKey(),
         callCalls(&inlineCalls));
  // CHECK-NEXT: inlineKey=5 calls=42

  VirtualBaseDerived virtualBase;
  printf("virtualBaseKey=%d overridden=%d\n", virtualBase.virtualBaseKey(),
         callOverridden(&virtualBase));
  // CHECK-NEXT: virtualBaseKey=6 overridden=2

  DefaultedAssignment from, to;
  from.field.stored = 10;
  assign(&to, &from);
  printf("assignmentKey=%d stored=%d\n", to.assignmentKey(), to.field.stored);
  // CHECK-NEXT: assignmentKey=7 stored=11

  UsedAssignment usedFrom, usedTo;
  usedFrom.field.stored = 20;
  assign(&usedTo, &usedFrom);
  printf("usedKey=%d stored=%d\n", usedTo.usedKey(), usedTo.field.stored);
  // CHECK-NEXT: usedKey=8 stored=21

  return 0;
}
