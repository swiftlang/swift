/// A module built when only `@class Foo;` or `@protocol Bar;` was visible
/// refers to Foo and Bar in the module of the forward declaration. A client
/// that also imports the defining module must load it without a diagnostic.

// REQUIRES: objc_interop
// REQUIRES: swift_feature_ImportObjcForwardDeclarations

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -emit-module \
// RUN:   %t/Producer.swift -module-name Producer -I %t \
// RUN:   -enable-upcoming-feature ImportObjcForwardDeclarations \
// RUN:   -o %t/Producer.swiftmodule
// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -typecheck \
// RUN:   %t/Consumer.swift -I %t \
// RUN:   -enable-upcoming-feature ImportObjcForwardDeclarations \
// RUN:   -warnings-as-errors

/// A class that really moved to another module still gets the warning.
// RUN: cp %t/MovedDef.h %t/Old.h
// RUN: cp %t/Empty.h %t/New.h
// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -emit-module \
// RUN:   %t/MovedProducer.swift -module-name MovedProducer -I %t \
// RUN:   -o %t/MovedProducer.swiftmodule
// RUN: cp %t/Empty.h %t/Old.h
// RUN: cp %t/MovedDef.h %t/New.h
// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -typecheck \
// RUN:   %t/MovedConsumer.swift -I %t -diagnostic-style llvm 2>&1 \
// RUN:   | %FileCheck %s --check-prefix=CHECK-MOVED
// CHECK-MOVED: warning: reference to type 'Moved' broken by a context change; 'Moved' was expected to be in 'Old', but now a candidate is found only in 'New'

//--- module.modulemap
module Def { header "Def.h" export * }
module Fwd { header "Fwd.h" export * }
module Base { header "Base.h" export * }
module Old { header "Old.h" export * }
module New { header "New.h" export * }

//--- Def.h
#import <objc/NSObject.h>
@interface Foo : NSObject
@end
@protocol Bar <NSObject>
@end

//--- Fwd.h
@class Foo;
@protocol Bar;

//--- Base.h
#import <objc/NSObject.h>
#import "Fwd.h"
@interface Base : NSObject
- (nonnull instancetype)initWithFoo:(nullable Foo *)foo
                                bar:(nullable id<Bar>)bar
    __attribute__((objc_designated_initializer));
- (nonnull instancetype)init __attribute__((unavailable));
@end

//--- Producer.swift
import Base
public final class Sub: Base {
  public init(x: Int) { super.init(foo: nil, bar: nil) }
}

//--- Consumer.swift
import Def
import Producer
public func make() -> AnyObject { Sub(x: 1) }

//--- MovedDef.h
#import <objc/NSObject.h>
@interface Moved : NSObject
@end

//--- Empty.h

//--- MovedProducer.swift
import Old
import New
public func makeMoved() -> Moved { Moved() }

//--- MovedConsumer.swift
import MovedProducer
public func use() -> AnyObject { makeMoved() }
