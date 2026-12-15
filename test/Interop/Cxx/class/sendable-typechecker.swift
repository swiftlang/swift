// RUN: %target-typecheck-verify-swift -verify-ignore-unrelated -I %S/Inputs -swift-version 6 -cxx-interoperability-mode=default -target %target-swift-5.8-abi-triple -verify-additional-prefix strict- -enable-experimental-feature StrictInteropConcurrency
// RUN: %target-typecheck-verify-swift -verify-ignore-unrelated -I %S/Inputs -swift-version 6 -cxx-interoperability-mode=default -target %target-swift-5.8-abi-triple -verify-additional-prefix swift6-
// RUN: %target-typecheck-verify-swift -verify-ignore-unrelated -I %S/Inputs -swift-version 5 -cxx-interoperability-mode=default -target %target-swift-5.8-abi-triple -verify-additional-prefix swift5-

// REQUIRES: swift_feature_StrictInteropConcurrency

import Sendable 
// expected-strict-warning@-1 {{add '@preconcurrency' to treat 'Sendable'-related errors from module 'Sendable' as warnings}}
// expected-swift6-warning@-2 {{add '@preconcurrency' to treat 'Sendable'-related errors from module 'Sendable' as warnings}}
// expected-swift5-warning@-3 {{add '@preconcurrency' to suppress 'Sendable'-related warnings from module 'Sendable'}}

func takesSendable<T: Sendable>(_ x: T.Type) {}
func takesSendable<T>(_: T.Type) where T: Sendable, T: ~Copyable {}
func takesSendable(_: @Sendable () -> Void) {}

// expected-strict-error@+2 {{type 'HasPrivatePointerField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasPrivatePointerField' does not conform to the 'Sendable' protocol}}
takesSendable(HasPrivatePointerField.self)
// expected-strict-error@+2 {{type 'HasProtectedPointerField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasProtectedPointerField' does not conform to the 'Sendable' protocol}}
takesSendable(HasProtectedPointerField.self)
// expected-strict-error@+2 {{type 'HasPublicPointerField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasPublicPointerField' does not conform to the 'Sendable' protocol}}
takesSendable(HasPublicPointerField.self)

takesSendable(HasPrivateIntField.self)
takesSendable(HasProtectedIntField.self)
takesSendable(HasPublicIntField.self)

// expected-strict-error@+2 {{type 'HasReferenceField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasReferenceField' does not conform to the 'Sendable' protocol}}
takesSendable(HasReferenceField.self)

// expected-strict-error@+2 {{type 'HasPrivateNonSendableField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasPrivateNonSendableField' does not conform to the 'Sendable' protocol}}
takesSendable(HasPrivateNonSendableField.self)
// expected-strict-error@+2 {{type 'HasProtectedNonSendableField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasProtectedNonSendableField' does not conform to the 'Sendable' protocol}}
takesSendable(HasProtectedNonSendableField.self)
// expected-strict-error@+2 {{type 'HasPublicNonSendableField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasPublicNonSendableField' does not conform to the 'Sendable' protocol}}
takesSendable(HasPublicNonSendableField.self)

takesSendable(HasPrivateSendableField.self)
takesSendable(HasProtectedSendableField.self)
takesSendable(HasPublicSendableField.self)

// expected-strict-error@+2 {{type 'DerivedFromHasPublicPointerField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'DerivedFromHasPublicPointerField' does not conform to the 'Sendable' protocol}}
takesSendable(DerivedFromHasPublicPointerField.self)
// expected-strict-error@+2 {{type 'DerivedFromHasPublicNonSendableField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'DerivedFromHasPublicNonSendableField' does not conform to the 'Sendable' protocol}}
takesSendable(DerivedFromHasPublicNonSendableField.self)
// expected-strict-error@+2 {{type 'DerivedFromHasPrivatePointerField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'DerivedFromHasPrivatePointerField' does not conform to the 'Sendable' protocol}}
takesSendable(DerivedFromHasPrivatePointerField.self)

// expected-strict-error@+2 {{type 'DerivedPrivatelyFromHasPublicPointerField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'DerivedPrivatelyFromHasPublicPointerField' does not conform to the 'Sendable' protocol}}
takesSendable(DerivedPrivatelyFromHasPublicPointerField.self)
// expected-strict-error@+2 {{type 'DerivedPrivatelyFromHasPublicNonSendableField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'DerivedPrivatelyFromHasPublicNonSendableField' does not conform to the 'Sendable' protocol}}
takesSendable(DerivedPrivatelyFromHasPublicNonSendableField.self)
// expected-strict-error@+2 {{type 'DerivedPrivatelyFromHasPrivatePointerField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'DerivedPrivatelyFromHasPrivatePointerField' does not conform to the 'Sendable' protocol}}
takesSendable(DerivedPrivatelyFromHasPrivatePointerField.self)

func checkSendableRef(k: borrowing SendableKlass) {
  takesSendable(SendableKlass.self)  // Ok
  // expected-swift5-warning@+1 {{converting non-Sendable function value to '@Sendable () -> Void' may introduce data races}}
  takesSendable(k.test)
}

// expected-strict-error@+2 {{type 'DerivedProtectedFromHasPublicPointerField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'DerivedProtectedFromHasPublicPointerField' does not conform to the 'Sendable' protocol}}
takesSendable(DerivedProtectedFromHasPublicPointerField.self)
// expected-strict-error@+2 {{type 'DerivedProtectedFromHasPublicNonSendableField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'DerivedProtectedFromHasPublicNonSendableField' does not conform to the 'Sendable' protocol}}
takesSendable(DerivedProtectedFromHasPublicNonSendableField.self)
// expected-strict-error@+2 {{type 'DerivedProtectedFromHasPrivatePointerField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'DerivedProtectedFromHasPrivatePointerField' does not conform to the 'Sendable' protocol}}
takesSendable(DerivedProtectedFromHasPrivatePointerField.self)

takesSendable(DerivedFromHasPublicSendableField.self)
takesSendable(DerivedFromHasProtectedSendableField.self)
takesSendable(DerivedFromHasPrivateSendableField.self)

takesSendable(BoxInt.self)
// expected-strict-error@+2 {{type 'BoxPtr' (aka 'Box<UnsafeMutablePointer<CInt>>') does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'BoxPtr' (aka 'Box<UnsafeMutablePointer<CInt>>') does not conform to the 'Sendable' protocol}}
takesSendable(BoxPtr.self)
takesSendable(HasSendableTemplateField.self)
// expected-strict-error@+2 {{type 'HasNonSendableTemplateField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasNonSendableTemplateField' does not conform to the 'Sendable' protocol}}
takesSendable(HasNonSendableTemplateField.self)

takesSendable(NonCopyablePlain.self)
// expected-strict-error@+2 {{type 'NonCopyableWithPointer' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'NonCopyableWithPointer' does not conform to the 'Sendable' protocol}}
takesSendable(NonCopyableWithPointer.self)

// expected-strict-error@+2 {{type 'ExplicitlyNonSendable' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'ExplicitlyNonSendable' does not conform to the 'Sendable' protocol}}
takesSendable(ExplicitlyNonSendable.self)

takesSendable(HasIntArray.self)
// expected-strict-error@+2 {{type 'HasPointerArray' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasPointerArray' does not conform to the 'Sendable' protocol}}
takesSendable(HasPointerArray.self)
// expected-strict-error@+2 {{type 'HasTypedefPointerArray' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasTypedefPointerArray' does not conform to the 'Sendable' protocol}}
takesSendable(HasTypedefPointerArray.self)
// expected-strict-error@+2 {{type 'HasPointerArrayTypedef' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasPointerArrayTypedef' does not conform to the 'Sendable' protocol}}
takesSendable(HasPointerArrayTypedef.self)
// expected-strict-error@+2 {{type 'HasMultiDimPointerArray' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasMultiDimPointerArray' does not conform to the 'Sendable' protocol}}
takesSendable(HasMultiDimPointerArray.self)
// expected-strict-error@+2 {{type 'HasNonSendableRecordArray' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasNonSendableRecordArray' does not conform to the 'Sendable' protocol}}
takesSendable(HasNonSendableRecordArray.self)
takesSendable(HasSendableRecordArray.self)
// expected-strict-error@+1 {{type 'HasFlexiblePointerArray' does not conform to the 'Sendable' protocol}}
takesSendable(HasFlexiblePointerArray.self)

// expected-strict-error@+2 {{type 'HasExplicitlyNonSendableField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasExplicitlyNonSendableField' does not conform to the 'Sendable' protocol}}
takesSendable(HasExplicitlyNonSendableField.self)
// expected-strict-error@+2 {{type 'HasNestedExplicitlyNonSendableField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasNestedExplicitlyNonSendableField' does not conform to the 'Sendable' protocol}}
takesSendable(HasNestedExplicitlyNonSendableField.self)
// Only StrictInteropConcurrency sees the annotation on the base.
// expected-strict-error@+1 {{type 'DerivedFromExplicitlyNonSendable' does not conform to the 'Sendable' protocol}}
takesSendable(DerivedFromExplicitlyNonSendable.self)

takesSendable(HasFunctionPointerField.self)
takesSendable(HasFunctionPointerTypedefField.self)
takesSendable(HasFunctionReferenceField.self)

takesSendable(UncheckedSendableWithPointer.self)
takesSendable(HasUncheckedSendableField.self)
// expected-strict-error@+2 {{type 'HasUncheckedPtrToSendableField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasUncheckedPtrToSendableField' does not conform to the 'Sendable' protocol}}
takesSendable(HasUncheckedPtrToSendableField.self)
takesSendable(HasNestedUncheckedSendableField.self)
takesSendable(HasUncheckedSendableArray.self)
// expected-strict-error@+2 {{type 'HasUncheckedSendableAndPointerField' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HasUncheckedSendableAndPointerField' does not conform to the 'Sendable' protocol}}
takesSendable(HasUncheckedSendableAndPointerField.self)

// Swift's sendability inference sees the base's fields as fields of the derived type, without the
// base's annotation. Only when 'StrictInteropConcurrency' is enabled, and we call the 'ClangTypeSendability' request, is 'DerivedFromUncheckedSendable' resolved as Sendable.
// expected-swift6-warning@+1 {{type 'DerivedFromUncheckedSendable' does not conform to the 'Sendable' protocol}}
takesSendable(DerivedFromUncheckedSendable.self)
takesSendable(BoxUncheckedSendable.self)

// expected-strict-error@+1 {{type 'HasAtomicPointerField' does not conform to the 'Sendable' protocol}}
takesSendable(HasAtomicPointerField.self)

// expected-strict-error@+2 {{type 'ImmortalRef' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'ImmortalRef' does not conform to the 'Sendable' protocol}}
takesSendable(ImmortalRef.self)
// expected-strict-error@+2 {{type 'SharedRef' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'SharedRef' does not conform to the 'Sendable' protocol}}
takesSendable(SharedRef.self)
takesSendable(SendableRef.self)

// expected-strict-error@+1 {{type 'HoldsSendableRef' does not conform to the 'Sendable' protocol}}
takesSendable(HoldsSendableRef.self)
// expected-strict-error@+2 {{type 'HoldsNonSendableRef' does not conform to the 'Sendable' protocol}}
// expected-swift6-warning@+1 {{type 'HoldsNonSendableRef' does not conform to the 'Sendable' protocol}}
takesSendable(HoldsNonSendableRef.self)

// A Swift type that stores a non-Sendable C++ type.
struct SwiftWrapper: Sendable {
  // expected-strict-error@+2 {{stored property 'p' of 'Sendable'-conforming struct 'SwiftWrapper' has non-Sendable type 'HasPublicPointerField'}}
  // expected-swift6-warning@+1 {{stored property 'p' of 'Sendable'-conforming struct 'SwiftWrapper' has non-Sendable type 'HasPublicPointerField'}}
  var p: HasPublicPointerField
}
