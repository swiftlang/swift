// REQUIRES: objc_interop

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-symbolgraph-extract -sdk %clang-importer-sdk -module-name ObsoletedVariants -Fsystem %t -output-dir %t -pretty-print -v
// RUN: %FileCheck %s --input-file %t/ObsoletedVariants.symbols.json --check-prefix=CLASS
// RUN: %FileCheck %s --input-file %t/ObsoletedVariants.symbols.json --check-prefix=CLASS-OBSOLETED
// RUN: %FileCheck %s --input-file %t/ObsoletedVariants@Base.symbols.json --check-prefix=EXTENSION
// RUN: %FileCheck %s --input-file %t/ObsoletedVariants@Base.symbols.json --check-prefix=EXTENSION-OBSOLETED

//--- Base.framework/Modules/module.modulemap
framework module Base [system] {
    header "Base.h"
}

//--- Base.framework/Headers/Base.h
@import Foundation;

@interface BaseClass : NSObject
@end

//--- ObsoletedVariants.framework/Modules/module.modulemap
framework module ObsoletedVariants [system] {
    header "ObsoletedVariants.h"
}

//--- ObsoletedVariants.framework/Headers/ObsoletedVariants.h
@import Foundation;
@import Base;

// The Swift 2 names of imported declarations are obsoleted in Swift 3, and are dropped.

@interface ObsoletedVariant : NSObject
// CLASS: "precise": "c:objc(cs)ObsoletedVariant(cm)variantWithURLString:"
// CLASS: "init(urlString:)"
// CLASS-OBSOLETED-NOT: "init(URLString:)"
+ (instancetype)variantWithURLString:(NSString *)urlString;
@end

@interface BaseClass (URLStringFactory)
// EXTENSION: "precise": "c:objc(cs)BaseClass(cm)baseClassWithURLString:"
// EXTENSION: "init(urlString:)"
// EXTENSION-OBSOLETED-NOT: "init(URLString:)"
+ (instancetype)baseClassWithURLString:(NSString *)urlString;
@end
