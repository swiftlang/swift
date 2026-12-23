// REQUIRES: objc_interop

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -typecheck \
// RUN:   -F %S/Inputs -module-name Mixed -import-underlying-module \
// RUN:   -internal-import-bridging-header %t/Bridge.h \
// RUN:   -emit-objc-header-path %t/internal.h %t/main.swift
// RUN: %FileCheck %s --input-file=%t/internal.h \
// RUN:   --implicit-check-not='@import Mixed;' --implicit-check-not=__ObjC \
// RUN:   --implicit-check-not=Bridge.h
// RUN: %check-in-clang -F %S/Inputs %t/internal.h

// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -typecheck \
// RUN:   -F %S/Inputs -module-name Mixed -import-underlying-module \
// RUN:   -import-bridging-header %t/Bridge.h -bridging-header-directory-for-print "" \
// RUN:   -D USE_BRIDGE -emit-objc-header-path %t/ordinary.h %t/main.swift
// RUN: %FileCheck %s --check-prefixes=CHECK,ORDINARY --input-file=%t/ordinary.h \
// RUN:   --implicit-check-not='@import Mixed;' --implicit-check-not=__ObjC
// RUN: %check-in-clang -F %S/Inputs -I %t %t/ordinary.h

// CHECK: #import <Mixed/Mixed.h>
// ORDINARY: #import "Bridge.h"
// CHECK: @interface Controller : NSObject

//--- Bridge.h
@protocol BridgeProtocol
@end

//--- main.swift
import Foundation

@objc public class Controller: NSObject, CustomProto {}

#if USE_BRIDGE
extension Controller: BridgeProtocol {}
#endif
