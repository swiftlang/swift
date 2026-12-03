// RUN: %target-typecheck-verify-swift -I %S/Inputs -cxx-interoperability-mode=default \
// RUN:     -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}protected-special-member.h \
// RUN:     -suppress-notes -verify-ignore-unrelated
//
// UNSUPPORTED: OS=windows-msvc
// Fails on Windows due to https://github.com/swiftlang/swift/issues/67288

import ProtectedSpecialMember

let pd = ProtectedDtor() // expected-error {{cannot be used because it contains C++ class 'ProtectedDtor', which can only be used as a base class because its destructor is protected}}

let ipd = InheritsProtectedDtor()
let _ = ipd.inDerived
let _ = ipd.fromBase

let pipd = PrivatelyInheritsProtectedDtor()
let _ = pipd.inDerived

let pdf = ProtectedDtorField() // expected-error {{cannot find 'ProtectedDtorField' in scope}}

let pdbf = ProtectedDtorBaseAndField() // expected-error {{cannot find 'ProtectedDtorBaseAndField' in scope}}

func copy<T: Copyable>(_ _: T) {}

let pc = ProtectedCopy() // expected-error {{C++ class 'ProtectedCopy', which can only be used as a base class because its copy constructor is protected and it has no public move constructor}}

let ipc = InheritsProtectedCopy()
copy(ipc)
let _ = ipc.fromBase

let pipc = PrivatelyInheritsProtectedCopy()
copy(pipc)

let pipipc = PrivatelyInheritsPrivatelyInheritsProtectedCopy()
copy(pipipc)

let pcf = ProtectedCopyField() // expected-error {{cannot find 'ProtectedCopyField' in scope}}

let pcfb = ProtectedCopyBaseAndField() // expected-error {{cannot find 'ProtectedCopyBaseAndField' in scope}}

let vpc = VecOfProtectedCopy() // expected-error {{cannot find 'VecOfProtectedCopy' in scope}}

let vipc = VecOfInheritsProtectedCopy()
copy(vipc)

let fvpc = FieldVecOfProtectedCopy() // expected-error {{cannot find 'FieldVecOfProtectedCopy' in scope}}

let fvipc = FieldVecOfInheritsProtectedCopy(1, 2, 3)
copy(fvipc)

let pm = ProtectedMove() // expected-error {{C++ class 'ProtectedMove', which can only be used as a base class because its move constructor is protected and it has no public copy constructor}}

let ipm = InheritsProtectedMove()
copy(ipm) // expected-error {{conform to 'Copyable'}}
let _ = ipm.fromBase

let vpm = VecOfProtectedMove() // expected-error {{cannot find 'VecOfProtectedMove' in scope}}

let vipm = VecOfInheritsProtectedMove()
copy(vipm) // expected-error {{conform to 'Copyable'}}

let fvpm = FieldVecOfProtectedMove() // expected-error {{cannot find 'FieldVecOfProtectedMove' in scope}}

let fvipm = FieldVecOfInheritsProtectedMove()
copy(fvipm) // expected-error {{conform to 'Copyable'}}

let pcwm  = ProtectedCopyWithMove()
copy(pcwm) // expected-error {{conform to 'Copyable'}}

let ipcwm = InheritsProtectedCopyWithMove()
copy(ipcwm)

let pcmf = ProtectedCopyWithMoveField()
copy(pcmf) // expected-error {{conform to 'Copyable'}}

let pcmbf = ProtectedCopyWithMoveBaseAndField()
copy(pcmbf) // expected-error {{conform to 'Copyable'}}

// Swift copies TaggedIdentifier field by field, but its base class does not
// make it unusable.
let id = TaggedIdentifier(42)
copy(id)
let _ = id.toInt()

let _: IdentifierBase? = nil // expected-error {{C++ class 'IdentifierBase', which can only be used as a base class because its destructor is protected}}

// Pointers to a class that can only be used as a base class are fine, but
// values of that class are not, even if Swift code doesn't name the class.
var mutableId = TaggedIdentifier(42)
let _ = asIdentifierBase(&mutableId)

func idBasePointer(_ p: UnsafeMutablePointer<IdentifierBase>) {
  let _ = p
}

func idBasePointee(_ p: UnsafeMutablePointer<IdentifierBase>) {
  let _ = p.pointee.toInt() // expected-error {{cannot be used because it contains C++ class 'IdentifierBase'}}
}

func idBaseMove(_ p: UnsafeMutablePointer<IdentifierBase>) {
  let _ = p.move() // expected-error {{cannot be used because it contains C++ class 'IdentifierBase'}}
}
