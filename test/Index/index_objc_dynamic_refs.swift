// RUN: %target-swift-ide-test -print-indexed-symbols -source-filename %s | %FileCheck %s
// REQUIRES: objc_interop

import Foundation

// CHECK: [[@LINE+1]]:16 | protocol(internal)/Swift | AProtocol | [[AProtocol_USR:.*]] | Def
@objc protocol AProtocol {
    @objc optional func dynamicMethod()
    // CHECK: [[@LINE-1]]:25 | instance-method(internal)/Swift | dynamicMethod() | [[DynamicMethod_USR:.*]] | Def
    @objc optional var property: String { get }
    // CHECK: [[@LINE-1]]:24 | instance-property(internal)/Swift | property | [[DynamicProperty_USR:.*]] | Def
    // CHECK: [[@LINE-2]]:43 | instance-method/acc-get/Swift | getter:property | [[DynamicPropertyGet_USR:.*]] | Def
    @objc optional subscript(index: Int) -> Int { get }
    // CHECK: [[@LINE-1]]:20 | instance-property/subscript(internal)/Swift | subscript(_:) | [[DynamicSubscript_USR:.*]] | Def
    // CHECK: [[@LINE-2]]:51 | instance-method/acc-get/Swift | getter:subscript(_:) | {{.*}} | Def
}

class AClass {

    weak var objcDelegate: AProtocol?
    // CHECK: [[@LINE-1]]:14 | instance-property(internal)/Swift | objcDelegate | [[Delegate_USR:.*]] | Def

    func doSomething() {
        objcDelegate?.dynamicMethod?()
        // CHECK: [[@LINE-1]]:9 | instance-property/Swift | objcDelegate | [[Delegate_USR]] | Ref
        // CHECK: [[@LINE-2]]:23 | instance-method/Swift | dynamicMethod() | [[DynamicMethod_USR]] | Ref,Call,Dyn,RelRec,RelCall,RelCont | rel: 2
        // CHECK-NEXT: RelCall,RelCont | instance-method/Swift | doSomething()
        // CHECK-NEXT: RelRec | protocol/Swift | AProtocol | [[AProtocol_USR]]
        _ = objcDelegate?.property
        // CHECK: [[@LINE-1]]:13 | instance-property/Swift | objcDelegate | [[Delegate_USR]] | Ref
        // CHECK: [[@LINE-2]]:27 | instance-property/Swift | property | [[DynamicProperty_USR]] | Ref,Read,Dyn,RelRec,RelCont | rel: 2
        // CHECK-NEXT: RelCont | instance-method/Swift | doSomething()
        // CHECK-NEXT: RelRec | protocol/Swift | AProtocol | [[AProtocol_USR]]
        // CHECK: [[@LINE-5]]:27 | instance-method/acc-get/Swift | getter:property | [[DynamicPropertyGet_USR]] | Ref,Call,Dyn,Impl,RelRec,RelCall,RelCont | rel: 2
        // CHECK-NEXT: RelCall,RelCont | instance-method/Swift | doSomething()
        // CHECK-NEXT: RelRec | protocol/Swift | AProtocol | [[AProtocol_USR]]
        _ = objcDelegate?[0]
        // CHECK: [[@LINE-1]]:13 | instance-property/Swift | objcDelegate | [[Delegate_USR]] | Ref
        // CHECK: [[@LINE-2]]:26 | instance-property/subscript/Swift | subscript(_:) | [[DynamicSubscript_USR]] | Ref,Read,Dyn,RelRec,RelCont | rel: 2
        // CHECK-NEXT: RelCont | instance-method/Swift | doSomething()
        // CHECK-NEXT: RelRec | protocol/Swift | AProtocol | [[AProtocol_USR]]
        // CHECK: [[@LINE-5]]:26 | instance-method/acc-get/Swift | getter:subscript(_:) | {{.*}} | Ref,Call,Dyn,Impl,RelRec,RelCall,RelCont | rel: 2
        // CHECK-NEXT: RelCall,RelCont | instance-method/Swift | doSomething()
        // CHECK-NEXT: RelRec | protocol/Swift | AProtocol | [[AProtocol_USR]]
    }
}

class HasObjCMembers {
    @objc func instanceMethod() {}
    // CHECK: [[@LINE-1]]:16 | instance-method(internal)/Swift | instanceMethod() | [[InstanceMethod_USR:.*]] | Def
    @objc var instanceProperty: Int = 0
    // CHECK: [[@LINE-1]]:15 | instance-property(internal)/Swift | instanceProperty | [[InstanceProperty_USR:.*]] | Def
    @objc static func staticMethod() {}
    // CHECK: [[@LINE-1]]:23 | static-method(internal)/Swift | staticMethod() | [[StaticMethod_USR:.*]] | Def
    @objc class func classMethod() {}
    // CHECK: [[@LINE-1]]:22 | class-method(internal)/Swift | classMethod() | [[ClassMethod_USR:.*]] | Def
}

final class FinalClass {
    @objc func finalClassMethod() {}
    // CHECK: [[@LINE-1]]:16 | instance-method(internal)/Swift | finalClassMethod() | [[FinalClassMethod_USR:.*]] | Def
}

class HasFinalMethod {
    @objc final func finalMethod() {}
    // CHECK: [[@LINE-1]]:22 | instance-method(internal)/Swift | finalMethod() | [[FinalMethod_USR:.*]] | Def
}

// Lookups on `AnyObject` are dynamic, even if the declaration found by lookup
// is final or static, but there is no known receiver type.
func anyObjectLookups(_ obj: AnyObject, _ type: AnyObject.Type) {
    obj.instanceMethod?()
    // CHECK: [[@LINE-1]]:9 | instance-method/Swift | instanceMethod() | [[InstanceMethod_USR]] | Ref,Call,Dyn,RelCall,RelCont | rel: 1
    obj.instanceMethod!()
    // CHECK: [[@LINE-1]]:9 | instance-method/Swift | instanceMethod() | [[InstanceMethod_USR]] | Ref,Call,Dyn,RelCall,RelCont | rel: 1
    _ = obj.instanceProperty
    // CHECK: [[@LINE-1]]:13 | instance-property/Swift | instanceProperty | [[InstanceProperty_USR]] | Ref,Read,Dyn,RelCont | rel: 1
    obj.finalClassMethod?()
    // CHECK: [[@LINE-1]]:9 | instance-method/Swift | finalClassMethod() | [[FinalClassMethod_USR]] | Ref,Call,Dyn,RelCall,RelCont | rel: 1
    obj.finalMethod?()
    // CHECK: [[@LINE-1]]:9 | instance-method/Swift | finalMethod() | [[FinalMethod_USR]] | Ref,Call,Dyn,RelCall,RelCont | rel: 1
    type.staticMethod?()
    // CHECK: [[@LINE-1]]:10 | static-method/Swift | staticMethod() | [[StaticMethod_USR]] | Ref,Call,Dyn,RelCall,RelCont | rel: 1
    type.classMethod?()
    // CHECK: [[@LINE-1]]:10 | class-method/Swift | classMethod() | [[ClassMethod_USR]] | Ref,Call,Dyn,RelCall,RelCont | rel: 1
    _ = obj.instanceProperty.map { $0 + 1 }
    // CHECK: [[@LINE-1]]:13 | instance-property/Swift | instanceProperty | [[InstanceProperty_USR]] | Ref,Read,Dyn,RelCont | rel: 1

    // Unapplied references are not calls, so they are not dynamic either.
    let unapplied = obj.instanceMethod
    // CHECK: [[@LINE-1]]:25 | instance-method/Swift | instanceMethod() | [[InstanceMethod_USR]] | Ref,RelCont | rel: 1
    _ = unapplied
}

func concreteCalls(_ final: FinalClass, _ base: HasObjCMembers) {
    final.finalClassMethod()
    // CHECK: [[@LINE-1]]:11 | instance-method/Swift | finalClassMethod() | [[FinalClassMethod_USR]] | Ref,Call,RelCall,RelCont | rel: 1
    HasObjCMembers.staticMethod()
    // CHECK: [[@LINE-1]]:20 | static-method/Swift | staticMethod() | [[StaticMethod_USR]] | Ref,Call,RelCall,RelCont | rel: 1
    base.instanceMethod()
    // CHECK: [[@LINE-1]]:10 | instance-method/Swift | instanceMethod() | [[InstanceMethod_USR]] | Ref,Call,Dyn,RelRec,RelCall,RelCont | rel: 2
}
