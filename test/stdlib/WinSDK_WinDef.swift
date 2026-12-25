// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -I %t %t/main.swift
// RUN: %target-swift-frontend -typecheck -verify -I %t %t/main.swift -cxx-interoperability-mode=default

// REQUIRES: OS=windows-msvc

// <windows.h> is not modular, but it includes headers that the WinSDK module
// declares, such as <sdkddkver.h>, before it includes <windef.h>. A Clang
// module that includes <windows.h> therefore imports WinSDK before <windows.h>
// reaches <windef.h>, which WinSDK's own build has already included, so the
// include is skipped. Make sure that the declarations of <windef.h>, such as
// HWND, are still visible to that module.

//--- module.modulemap
module IncludesWindowsH {
  header "IncludesWindowsH.h"
  export *
}

//--- IncludesWindowsH.h
#include <windows.h>

HWND IncludesWindowsH_getWindow(void);
RECT IncludesWindowsH_getRect(HWND window);

//--- main.swift
import IncludesWindowsH

let window: HWND? = IncludesWindowsH_getWindow()
let _: RECT = IncludesWindowsH_getRect(window)
