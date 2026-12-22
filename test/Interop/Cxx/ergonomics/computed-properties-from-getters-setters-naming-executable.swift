// RUN: %target-run-simple-swift(-I %S/Inputs -cxx-interoperability-mode=default)
//
// REQUIRES: executable_test
//
// Crash when running on windows: rdar://88391102
// XFAIL: OS=windows-msvc

import StdlibUnittest
import ComputedPropertiesFromGettersSettersNaming

var NamingTestSuite = TestSuite("ComputedPropertiesFromGettersSettersNaming")

NamingTestSuite.test("LongNameAllLower") {
    var a = LongNameAllLower()
    expectEqual(a.foo, 42)
    a.foo = 32
    expectEqual(a.foo, 32)
}

NamingTestSuite.test("LongNameAllUpper") {
    var b = LongNameAllUpper()
    expectEqual(b.foo, 42)
    b.foo = 32
    expectEqual(b.foo, 32)
}

NamingTestSuite.test("UpperCaseMix") {
    var c = UpperCaseMix()
    expectEqual(c.foo, 42)
    c.foo = 32
    expectEqual(c.foo, 32)
}

NamingTestSuite.test("GetterOnly") {
    let d = GetterOnly()
    expectEqual(d.foo, 42)
}

NamingTestSuite.test("UTF8Str") {
    var e  = UTF8Str()
    expectEqual(e.utf8Str, 42)
    e.utf8Str = 32
    expectEqual(e.utf8Str, 32)
}

NamingTestSuite.test("setters") {
    var f = IntGetterSetter()
    expectEqual(f.x, 42)
    f.x = 1
    expectEqual(f.x, 1)
}

NamingTestSuite.test("UpperCaseGetterSetter") {
    var g = UpperCaseGetterSetter()
    expectEqual(g.foo, 42)
    g.foo = 32
    expectEqual(g.foo, 32)
}

// rdar://89453106 (We need to handle imported properties that return a reference)
//NamingTestSuite.test("ref") {
//    var Object = RefGetterSetter()
//    var i: CInt = 2
//    withUnsafePointer(to: &i) { Object.x = $0 }
//    expectEqual(Object.x.pointee, 2)
//}

NamingTestSuite.test("const ref setter") {
    var object = ConstRefSetter()
    expectEqual(object.x, 42)
    object.x = 32
    expectEqual(object.x, 32)
}

NamingTestSuite.test("ptr") {
    var Object = PtrGetterSetter()
    var i: CInt = 2
    withUnsafeMutablePointer(to: &i) { Object.x! = $0 }
    expectEqual(Object.x!.pointee, 2)
}

NamingTestSuite.test("non trivial") {
    var Object = NonTrivialGetterSetter()
    expectEqual(Object.x.value, 42)
    Object.x = NonTrivial(value: 20)
    expectEqual(Object.x.value, 20)
}

NamingTestSuite.test("SnakeCaseGetterSetter") {
    var object = SnakeCaseGetterSetter()
    expectEqual(object.foo, 42)
    object.foo = 32
    expectEqual(object.foo, 32)
}

NamingTestSuite.test("SnakeCaseUTF8Str") {
    var object = SnakeCaseUTF8Str()
    expectEqual(object.utf8String, 42)
    object.utf8String = 32
    expectEqual(object.utf8String, 32)
}

NamingTestSuite.test("SnakeCaseMixed") {
    var object = SnakeCaseMixed()
    expectEqual(object.urlValue, 42)
    object.urlValue = 32
    expectEqual(object.urlValue, 32)
}

runAllTests()