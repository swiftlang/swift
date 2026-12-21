// RUN: %target-swift-frontend -typecheck -verify %s -I %S/Inputs -cxx-interoperability-mode=default

import ClassTemplateInstantiationErrors
import ClassTemplateNonTypeParameter

func swiftTemplateArgNotSupported() {
  var _ = MagicWrapper<Optional>(t: "asdf") // expected-error {{could not generate C++ types from the generic Swift types provided; the following Swift type(s) provided to 'MagicWrapper' could not be converted: Optional<_>}}
                                            // expected-error@-1 2 {{generic parameter 'Wrapped' could not be inferred}}
}

func swiftTemplateArgNotSupportedExplicitCtor() {
  var _: MagicWrapperWithExplicitCtor<String> = .init("asdf") // expected-error {{could not generate C++ types from the generic Swift types provided; the following Swift type(s) provided to 'MagicWrapperWithExplicitCtor' could not be converted: String}}
}

// Only type template parameters can be substituted from Swift.
func swiftArgForNonTypeTemplateParam() {
  let _: MagicArray<CInt, CInt>? = nil // expected-error {{could not generate C++ types from the generic Swift types provided; the following Swift type(s) provided to 'MagicArray' could not be converted: CInt}}
}
