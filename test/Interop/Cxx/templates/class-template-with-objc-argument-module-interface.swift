// RUN: %target-swift-ide-test -print-module -module-to-print=ClassTemplateWithObjCArgument -I %S/Inputs -source-filename=x -cxx-interoperability-mode=default | %FileCheck %s

// REQUIRES: objc_interop

// CHECK: typealias RetainPtrMenu = RetainPtr<__cxxObjCObject<Menu>>
// CHECK: typealias RetainPtrWindow = RetainPtr<__cxxObjCObject<Window>>
// CHECK: typealias RetainPtrMenuPtr = RetainPtr<Menu>
// CHECK: typealias RetainPtrWindowPtr = RetainPtr<Window>
// CHECK: typealias RetainPtrConstMenuPtr = RetainPtr<__cxxConst<Menu>>
// CHECK: typealias RetainPtrId = RetainPtr<AnyObject>
// CHECK: typealias RetainPtrIdProto = RetainPtr<any Proto1>
// CHECK: typealias RetainPtrIdProtos = RetainPtr<any Proto1 & Proto2>
// CHECK: typealias RetainPtrClass = RetainPtr<AnyClass>
// CHECK: typealias RetainPtrClassProto = RetainPtr<any Proto1.Type>
// CHECK: typealias RetainPtrClassProtos = RetainPtr<any (Proto1 & Proto2).Type>
// CHECK: typealias RetainPtrMenuProto = RetainPtr<Menu & Proto1>
// CHECK: typealias RetainPtrKindOfMenu = RetainPtr<__cxxKindOf<Menu>>
// CHECK: typealias RetainPtrGenericMenu = RetainPtr<GenericContainer<Menu>>
// CHECK: typealias RetainPtrGenericWindow = RetainPtr<GenericContainer<Window>>

// CHECK: typealias CompletionHandlerMenu = CompletionHandler<((__cxxRRef<RetainPtr<__cxxObjCObject<Menu>>>) -> Void)>
// CHECK: typealias CompletionHandlerWindow = CompletionHandler<((__cxxRRef<RetainPtr<__cxxObjCObject<Window>>>) -> Void)>

// CHECK: typealias RetainPtrUnsafeUnretainedId = RetainPtr<__cxxUnsafeUnretained<AnyObject>>
// CHECK: typealias RetainPtrWeakId = RetainPtr<__cxxWeak<AnyObject>>
// CHECK: typealias RetainPtrAutoreleasingId = RetainPtr<__cxxAutoreleasing<AnyObject>>
