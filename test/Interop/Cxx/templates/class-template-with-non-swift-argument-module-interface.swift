// RUN: %target-swift-ide-test -print-module -module-to-print=ClassTemplateWithNonSwiftArgument -I %S/Inputs -source-filename=x -cxx-interoperability-mode=default | %FileCheck %s

// Template arguments that have no Swift spelling must still produce distinct
// names for distinct specializations.

// CHECK: typealias BoxIntMemberPtr = Box<__cxxMemberPtr<HasMembers, CInt>>
// CHECK: typealias BoxFloatMemberPtr = Box<__cxxMemberPtr<HasMembers, CFloat>>
// CHECK: typealias BoxConstIntMemberPtr = Box<__cxxMemberPtr<HasMembers, __cxxConst<CInt>>>
// CHECK: typealias BoxIntBoxMemberPtr = Box<__cxxMemberPtr<Box<CInt>, CInt>>

// CHECK: typealias BoxMethodPtr = Box<__cxxMemberPtr<HasMembers, (() -> CInt)>>
// CHECK: typealias BoxMethodWithArgPtr = Box<__cxxMemberPtr<HasMembers, ((CInt) -> CInt)>>
// CHECK: typealias BoxConstMethodPtr = Box<__cxxMemberPtr<HasMembers, __cxxConstMethod<(() -> CInt)>>>
// CHECK: typealias BoxVolatileMethodPtr = Box<__cxxMemberPtr<HasMembers, __cxxVolatileMethod<(() -> CInt)>>>
// CHECK: typealias BoxLRefMethodPtr = Box<__cxxMemberPtr<HasMembers, __cxxLRefMethod<(() -> CInt)>>>
// CHECK: typealias BoxRRefMethodPtr = Box<__cxxMemberPtr<HasMembers, __cxxRRefMethod<(() -> CInt)>>>
// CHECK: typealias BoxConstLRefMethodPtr = Box<__cxxMemberPtr<HasMembers, __cxxConstMethod<__cxxLRefMethod<(() -> CInt)>>>>
// CHECK: typealias BoxNoexceptMethodPtr = Box<__cxxMemberPtr<HasMembers, __cxxNoexcept<(() -> CInt)>>>

// CHECK: typealias EmptyBoxFunc = EmptyBox<((CInt) -> Void)>
// CHECK: typealias EmptyBoxNoexceptFunc = EmptyBox<__cxxNoexcept<((CInt) -> Void)>>
// CHECK: typealias EmptyBoxVariadicFunc = EmptyBox<((CInt, CVarArg...) -> Void)>
// CHECK: typealias EmptyBoxVariadicOnlyFunc = EmptyBox<((CVarArg...) -> Void)>

// CHECK: typealias BoxBlock = Box<(@convention(block) (CInt) -> Void)>
// CHECK: typealias BoxBlockReturningInt = Box<(@convention(block) () -> CInt)>

// CHECK: typealias BoxAtomicInt = Box<Atomic<CInt>>
// CHECK: typealias BoxAtomicLong = Box<Atomic<CLong>>

// CHECK: typealias TagX = DataMemberTag<__cxxDecl<HasMembers.x, __cxxMemberPtr<HasMembers, CInt>>>
// CHECK: typealias TagY = DataMemberTag<__cxxDecl<HasMembers.y, __cxxMemberPtr<HasMembers, CInt>>>
// CHECK: typealias TagNull = DataMemberTag<nil as __cxxMemberPtr<HasMembers, CInt>>
// CHECK: typealias TagMethod = MethodTag<__cxxDecl<HasMembers.method(), __cxxMemberPtr<HasMembers, (() -> CInt)>>>
// CHECK: typealias TagMethodWithArg = MethodWithArgTag<__cxxDecl<HasMembers.method(_:), __cxxMemberPtr<HasMembers, ((CInt) -> CInt)>>>

// CHECK: typealias AutoTagGlobalPtr = AutoTag<__cxxDecl<globalInt, UnsafeMutablePointer<CInt>>>
// CHECK: typealias AutoTagGlobalFunc = AutoTag<__cxxDecl<globalFunc(_:), UnsafeMutablePointer<((CInt) -> CInt)>>>
// CHECK: typealias AutoTagNullPtr = AutoTag<nil as __cxxNullPtrT>
// CHECK: typealias AutoTagNullIntPtr = AutoTag<nil as UnsafeMutablePointer<CInt>>
// CHECK: typealias AutoTagNullFloatPtr = AutoTag<nil as UnsafeMutablePointer<CFloat>>

// CHECK: typealias RefTagGlobal = RefTag<__cxxDecl<globalInt, __cxxLRef<CInt>>>
