// Checks that cursor info reports references found through dynamic lookup
// (optional `@objc` protocol requirements and `AnyObject` lookups) as dynamic.

// REQUIRES: objc_interop

import Foundation

@objc protocol AProtocol {
  @objc optional func optionalMethod()
  @objc optional var optionalProperty: Int { get }
  @objc optional subscript(index: Int) -> Int { get }
}

class HasObjCMembers {
  @objc func instanceMethod() {}
  @objc var instanceProperty: Int = 0
  @objc static func staticMethod() {}
}

final class FinalClass {
  @objc func finalClassMethod() {}
}

func optionalRequirements(_ p: AProtocol) {
  // RUN: %sourcekitd-test -req=cursor -pos=%(line+1):5 %s -- %s | %FileCheck -check-prefix=CHECK-OPTMETHOD %s
  p.optionalMethod?()
  // CHECK-OPTMETHOD: source.lang.swift.ref.function.method.instance
  // CHECK-OPTMETHOD-NEXT: optionalMethod()
  // CHECK-OPTMETHOD: DYNAMIC
  // CHECK-OPTMETHOD: RECEIVERS BEGIN
  // CHECK-OPTMETHOD-NEXT: c:@M@cursor_dynamic_objc@objc(pl)AProtocol
  // CHECK-OPTMETHOD-NEXT: RECEIVERS END

  // RUN: %sourcekitd-test -req=cursor -pos=%(line+1):9 %s -- %s | %FileCheck -check-prefix=CHECK-OPTPROP %s
  _ = p.optionalProperty
  // CHECK-OPTPROP: source.lang.swift.ref.var.instance
  // CHECK-OPTPROP-NEXT: optionalProperty
  // CHECK-OPTPROP: DYNAMIC
  // CHECK-OPTPROP: RECEIVERS BEGIN
  // CHECK-OPTPROP-NEXT: c:@M@cursor_dynamic_objc@objc(pl)AProtocol
  // CHECK-OPTPROP-NEXT: RECEIVERS END

  // RUN: %sourcekitd-test -req=cursor -pos=%(line+1):8 %s -- %s | %FileCheck -check-prefix=CHECK-OPTSUBSCRIPT %s
  _ = p[0]
  // CHECK-OPTSUBSCRIPT: source.lang.swift.ref.function.subscript
  // CHECK-OPTSUBSCRIPT-NEXT: subscript(_:)
  // CHECK-OPTSUBSCRIPT: DYNAMIC
  // CHECK-OPTSUBSCRIPT: RECEIVERS BEGIN
  // CHECK-OPTSUBSCRIPT-NEXT: c:@M@cursor_dynamic_objc@objc(pl)AProtocol
  // CHECK-OPTSUBSCRIPT-NEXT: RECEIVERS END
}

func anyObjectLookups(_ obj: AnyObject, _ type: AnyObject.Type) {
  // RUN: %sourcekitd-test -req=cursor -pos=%(line+1):7 %s -- %s | %FileCheck -check-prefix=CHECK-ANYMETHOD %s
  obj.instanceMethod?()
  // CHECK-ANYMETHOD: source.lang.swift.ref.function.method.instance
  // CHECK-ANYMETHOD-NEXT: instanceMethod()
  // CHECK-ANYMETHOD: DYNAMIC
  // CHECK-ANYMETHOD: RECEIVERS BEGIN
  // CHECK-ANYMETHOD-NEXT: RECEIVERS END

  // RUN: %sourcekitd-test -req=cursor -pos=%(line+1):11 %s -- %s | %FileCheck -check-prefix=CHECK-ANYPROP %s
  _ = obj.instanceProperty
  // CHECK-ANYPROP: source.lang.swift.ref.var.instance
  // CHECK-ANYPROP-NEXT: instanceProperty
  // CHECK-ANYPROP: DYNAMIC
  // CHECK-ANYPROP: RECEIVERS BEGIN
  // CHECK-ANYPROP-NEXT: RECEIVERS END

  // RUN: %sourcekitd-test -req=cursor -pos=%(line+1):7 %s -- %s | %FileCheck -check-prefix=CHECK-ANYFINAL %s
  obj.finalClassMethod?()
  // CHECK-ANYFINAL: source.lang.swift.ref.function.method.instance
  // CHECK-ANYFINAL-NEXT: finalClassMethod()
  // CHECK-ANYFINAL: DYNAMIC
  // CHECK-ANYFINAL: RECEIVERS BEGIN
  // CHECK-ANYFINAL-NEXT: RECEIVERS END

  // RUN: %sourcekitd-test -req=cursor -pos=%(line+1):8 %s -- %s | %FileCheck -check-prefix=CHECK-ANYSTATIC %s
  type.staticMethod?()
  // CHECK-ANYSTATIC: source.lang.swift.ref.function.method.static
  // CHECK-ANYSTATIC-NEXT: staticMethod()
  // CHECK-ANYSTATIC: DYNAMIC
  // CHECK-ANYSTATIC: RECEIVERS BEGIN
  // CHECK-ANYSTATIC-NEXT: RECEIVERS END

  // RUN: %sourcekitd-test -req=cursor -pos=%(line+1):11 %s -- %s | %FileCheck -check-prefix=CHECK-ANYCHAINED %s
  _ = obj.instanceProperty.map { $0 + 1 }
  // CHECK-ANYCHAINED: source.lang.swift.ref.var.instance
  // CHECK-ANYCHAINED-NEXT: instanceProperty
  // CHECK-ANYCHAINED: DYNAMIC
  // CHECK-ANYCHAINED: RECEIVERS BEGIN
  // CHECK-ANYCHAINED-NEXT: RECEIVERS END
}

func concreteCalls(_ final: FinalClass) {
  // RUN: %sourcekitd-test -req=cursor -pos=%(line+1):9 %s -- %s | %FileCheck -check-prefix=CHECK-CONCRETEFINAL %s
  final.finalClassMethod()
  // CHECK-CONCRETEFINAL: source.lang.swift.ref.function.method.instance
  // CHECK-CONCRETEFINAL-NEXT: finalClassMethod()
  // CHECK-CONCRETEFINAL-NOT: DYNAMIC
}
