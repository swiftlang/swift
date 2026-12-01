// The @objc thunk of a Swift method that Objective-C++ calls through an
// Objective-C method with C++ reference parameters, as an `@objc @implementation`
// or as a protocol witness, takes them as the caller passes them, and the
// method is described with the type encodings clang emits.

// RUN: %target-swift-emit-ir -cxx-interoperability-mode=default \
// RUN:   -import-objc-header %S/Inputs/const-ref-parameter.h %s \
// RUN:   -module-name main | %FileCheck %s

// REQUIRES: objc_interop
// REQUIRES: concurrency
// REQUIRES: PTRSIZE=64

// CHECK: @_CLASS_METHODS_OptionsConsumerObjC = {{.*}} @"\01L_selector_data(consumerWithOptions:)", ptr @".str.{{[0-9]+}}.@24@0:8r^{OptionsStruct=if}16", {{.*}} @"\01L_selector_data(doThingWithOptions:)", ptr @".str.{{[0-9]+}}.i24@0:8r^{OptionsStruct=if}16"
// CHECK: @_INSTANCE_METHODS_OptionsConsumerObjC = {{.*}} @"\01L_selector_data(initWithOptions:)", ptr @".str.{{[0-9]+}}.@24@0:8r^{OptionsStruct=if}16", {{.*}} @"\01L_selector_data(doOtherThingWithOptions:)", ptr @".str.{{[0-9]+}}.f24@0:8r^{OptionsStruct=if}16", {{.*}} @"\01L_selector_data(consumeOptions:)", ptr @".str.{{[0-9]+}}.v24@0:8^{OptionsStruct=if}16"

import Foundation

@objc @implementation extension OptionsConsumerObjC {
  // CHECK-LABEL: define internal ptr @"$sSo19OptionsConsumerObjCC4mainE7optionsABSo0A6StructV_tcfcTo"(ptr %0, ptr %1, ptr %2)
  init(options: OptionsStruct) { super.init() }

  // CHECK-LABEL: define internal ptr @"$sSo19OptionsConsumerObjCC4mainE8consumer04withA0ABXDSo0A6StructV_tFZTo"(ptr %0, ptr %1, ptr %2)
  class func consumer(withOptions options: OptionsStruct) -> Self {
    fatalError()
  }

  // CHECK-LABEL: define internal i32 @"$sSo19OptionsConsumerObjCC4mainE7doThing04withA0s5Int32VSo0A6StructV_tFZTo"(ptr %0, ptr %1, ptr %2)
  class func doThing(withOptions options: OptionsStruct) -> Int32 { 0 }

  // CHECK-LABEL: define internal float @"$sSo19OptionsConsumerObjCC4mainE12doOtherThing04withA0SfSo0A6StructV_tFTo"(ptr %0, ptr %1, ptr %2)
  func doOtherThing(withOptions options: OptionsStruct) -> Float { 0 }

  // CHECK-LABEL: define internal void @"$sSo19OptionsConsumerObjCC4mainE07consumeA0yySo0A6StructVnFTo"(ptr %0, ptr %1, ptr %2)
  func consumeOptions(_ options: consuming OptionsStruct) {}
}

// The thunk of an async method copies the argument into the task it starts.
class OptionsAsyncConformer: NSObject, OptionsProtocolObjC {
  func doProtocolThing(withOptions options: OptionsStruct) -> Float { 0 }

  // CHECK-LABEL: define internal void @"$s4main21OptionsAsyncConformerC02doC5Thing04withB0ySo0B6StructV_tYaFTo"(ptr %0, ptr %1, ptr %2, ptr %3)
  func doAsyncThing(withOptions options: OptionsStruct) async {}
}
