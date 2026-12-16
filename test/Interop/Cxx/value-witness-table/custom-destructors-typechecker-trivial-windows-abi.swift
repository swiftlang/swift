// RUN: %target-typecheck-verify-swift -verify-ignore-unrelated -I %S/Inputs -enable-experimental-cxx-interop -Xcc -DWIN_TRIVIAL

// REQUIRES: OS=windows-msvc

// With WIN_TRIVIAL, these classes have a trivial copy constructor and a
// non-trivial destructor, so the MSVC ABI passes them in registers.
// https://github.com/swiftlang/swift/issues/67288

import CustomDestructor

func copy<T: Copyable>(_ _: T) {}

copy(HasUserProvidedDestructor())
copy(HasEmptyDestructorAndMemberWithUserDefinedConstructor())
copy(HasNonTrivialImplicitDestructor())
copy(HasNonTrivialDefaultedDestructor())
