// REQUIRES: swift_swift_parser

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// A value type needs `valueType: true`, which makes the lifecycle methods
// `mutating`, and a class the default; the other value doesn't compile.

// RUN: %target-swift-frontend %t/right.swift -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -verify
// RUN: not %target-swift-frontend -typecheck -diagnostic-style llvm -plugin-path %swift-plugin-dir %t/wrong-SwiftFinalClass.swift 2>&1 | %FileCheck --check-prefix=CLASS -DOWNER=SwiftFinalClass %s
// RUN: not %target-swift-frontend -typecheck -diagnostic-style llvm -plugin-path %swift-plugin-dir %t/wrong-SwiftOpenClass.swift 2>&1 | %FileCheck --check-prefix=CLASS -DOWNER=SwiftOpenClass %s
// RUN: not %target-swift-frontend -typecheck -diagnostic-style llvm -plugin-path %swift-plugin-dir %t/wrong-SwiftGenericClass.swift 2>&1 | %FileCheck --check-prefix=CLASS -DOWNER=SwiftGenericClass %s
// RUN: not %target-swift-frontend -typecheck -diagnostic-style llvm -plugin-path %swift-plugin-dir %t/wrong-SwiftNestedClass.swift 2>&1 | %FileCheck --check-prefix=CLASS -DOWNER=Nested %s
// RUN: not %target-swift-frontend -typecheck -diagnostic-style llvm -plugin-path %swift-plugin-dir %t/wrong-SwiftStruct.swift 2>&1 | %FileCheck --check-prefix=VALUE -DOWNER=SwiftStruct %s
// RUN: not %target-swift-frontend -typecheck -diagnostic-style llvm -plugin-path %swift-plugin-dir %t/wrong-SwiftNoncopyable.swift 2>&1 | %FileCheck --check-prefix=VALUE -DOWNER=SwiftNoncopyable %s

// A class or C++ reference type with `valueType: true`:
// CLASS: error: 'mutating' is not valid on instance methods in classes
// CLASS: note: in expansion of macro 'Pimpl' on extension of {{(generic )?}}class '[[OWNER]]' here

// A value type without it:
// VALUE: error: cannot assign to property: 'self' is immutable
// VALUE: note: in expansion of macro 'Pimpl' on extension of struct '[[OWNER]]' here

//--- right.swift
final class SwiftFinalClass { var storage: UnsafeMutableRawPointer?; init() {} }
@Pimpl("storage", valueType: false)
extension SwiftFinalClass { var count: Int = 0 }
func use(_ o: SwiftFinalClass) { o.initPimpl(count: 1); o.count += 1; o.deinitPimpl() }
extension SwiftFinalClass { func selfUse() { initPimpl(); deinitPimpl() } }

class SwiftOpenClass { var storage: UnsafeMutableRawPointer?; init() {} }
@Pimpl("storage", valueType: false)
extension SwiftOpenClass { var count: Int = 0 }
func use(_ o: SwiftOpenClass) { o.initPimpl(count: 1); o.count += 1; o.deinitPimpl() }
extension SwiftOpenClass { func selfUse() { initPimpl(); deinitPimpl() } }

final class SwiftGenericClass<T> { var storage: UnsafeMutableRawPointer?; init() {} }
@Pimpl("storage", valueType: false)
extension SwiftGenericClass { var count: Int = 0 }
func use(_ o: SwiftGenericClass<Int>) { o.initPimpl(count: 1); o.count += 1; o.deinitPimpl() }
extension SwiftGenericClass { func selfUse() { initPimpl(); deinitPimpl() } }

enum Outer { final class Nested { var storage: UnsafeMutableRawPointer?; init() {} } }
@Pimpl("storage", valueType: false)
extension Outer.Nested { var count: Int = 0 }
func use(_ o: Outer.Nested) { o.initPimpl(count: 1); o.count += 1; o.deinitPimpl() }
extension Outer.Nested { func selfUse() { initPimpl(); deinitPimpl() } }

struct SwiftStruct { var storage: UnsafeMutableRawPointer? }
@Pimpl("storage", valueType: true)
extension SwiftStruct { var count: Int = 0 }
func use(_ o: inout SwiftStruct) { o.initPimpl(count: 1); o.count += 1; o.deinitPimpl() }
extension SwiftStruct { mutating func selfUse() { initPimpl(); deinitPimpl() } }

struct SwiftNoncopyable: ~Copyable { var storage: UnsafeMutableRawPointer? }
@Pimpl("storage", valueType: true)
extension SwiftNoncopyable { var count: Int = 0 }
func use(_ o: inout SwiftNoncopyable) { o.initPimpl(count: 1); o.count += 1; o.deinitPimpl() }
extension SwiftNoncopyable { mutating func selfUse() { initPimpl(); deinitPimpl() } }
//--- wrong-SwiftFinalClass.swift
final class SwiftFinalClass { var storage: UnsafeMutableRawPointer?; init() {} }
@Pimpl("storage", valueType: true)
extension SwiftFinalClass { var count: Int = 0 }

//--- wrong-SwiftOpenClass.swift
class SwiftOpenClass { var storage: UnsafeMutableRawPointer?; init() {} }
@Pimpl("storage", valueType: true)
extension SwiftOpenClass { var count: Int = 0 }

//--- wrong-SwiftGenericClass.swift
final class SwiftGenericClass<T> { var storage: UnsafeMutableRawPointer?; init() {} }
@Pimpl("storage", valueType: true)
extension SwiftGenericClass { var count: Int = 0 }

//--- wrong-SwiftNestedClass.swift
enum Outer { final class Nested { var storage: UnsafeMutableRawPointer?; init() {} } }
@Pimpl("storage", valueType: true)
extension Outer.Nested { var count: Int = 0 }

//--- wrong-SwiftStruct.swift
struct SwiftStruct { var storage: UnsafeMutableRawPointer? }
@Pimpl("storage", valueType: false)
extension SwiftStruct { var count: Int = 0 }

//--- wrong-SwiftNoncopyable.swift
struct SwiftNoncopyable: ~Copyable { var storage: UnsafeMutableRawPointer? }
@Pimpl("storage", valueType: false)
extension SwiftNoncopyable { var count: Int = 0 }
