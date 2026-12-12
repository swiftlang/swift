// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend %t/Library.swift -parse-as-library -emit-module -module-name Library \
// RUN:   -emit-module-path %t/Library.swiftmodule

// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -verify -I %t -module-name Client \
// RUN:   -primary-file %t/Client.swift %t/Other.swift -o /dev/null
// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -verify -I %t -module-name Client \
// RUN:   %t/Client.swift %t/Other.swift -o /dev/null

// Globals declared in another file or module are accessed through an addressor that is only
// declared here, without a SILGlobalVariable. The globals in the other file are copyable, so that
// no notes point into it.

//--- Library.swift
public struct LibNC: ~Copyable {
  public var k = 0
  public init() {}
}

public var libraryNC = LibNC()
public let libraryLetNC = LibNC()

//--- Other.swift
var otherFileArray = [1]
let otherFileLetArray = [1]

//--- Client.swift
import Library

func consumeLib(_ v: consuming LibNC) {} // expected-note 2{{consider making this parameter 'borrowing' if 'consumeLib' does not need ownership of it}}
func borrowLib(_ v: borrowing LibNC) {}

func otherFileConsumedTwice() {
  _ = consume otherFileArray // expected-error {{missing reinitialization of global variable 'otherFileArray' after consume while accessing memory}} // expected-note {{write 'copy otherFileArray' to keep 'otherFileArray' valid after this consume}}
  _ = consume otherFileArray // expected-error {{missing reinitialization of global variable 'otherFileArray' after consume while accessing memory}} // expected-note {{write 'copy otherFileArray' to keep 'otherFileArray' valid after this consume}}
}

func otherFileLetConsumed() {
  _ = consume otherFileLetArray // expected-error {{'otherFileLetArray' is borrowed and cannot be consumed}} // expected-note {{write 'copy otherFileLetArray' to keep 'otherFileLetArray' valid after this consume}}
  _ = otherFileLetArray
}

func libraryConsumedTwice() {
  consumeLib(libraryNC) // expected-error {{missing reinitialization of global variable 'libraryNC' after consume while accessing memory}}
  consumeLib(libraryNC) // expected-error {{missing reinitialization of global variable 'libraryNC' after consume while accessing memory}}
}

func libraryLetConsumed() {
  consumeLib(libraryLetNC) // expected-error {{'libraryLetNC' is borrowed and cannot be consumed}}
  borrowLib(libraryLetNC)
}

func notConsumed() {
  otherFileArray.append(otherFileLetArray[0])
  otherFileArray = otherFileLetArray
  borrowLib(libraryNC)
  libraryNC.k += 1
  borrowLib(libraryLetNC)
}
