// RUN: %target-swift-frontend %s -typecheck -verify -I %S/Inputs -cxx-interoperability-mode=default -verify-ignore-unrelated

import StdEnableSharedFromThis

func s(_ _: SharableFromThis) {}
// std::enable_shared_from_this can only be used as a base class. The notes
// pointing to its protected destructor land in the C++ standard library
// headers, so they are ignored above rather than matched here.
func f(_ _: MalformedFoo) {} // expected-error {{because its destructor is protected}}
func i(_ _: MalformedInt) {} // expected-error {{because its destructor is protected}}
