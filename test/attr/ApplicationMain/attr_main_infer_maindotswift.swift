// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify %t/main.swift %t/helper.swift

// REQUIRES: swift_swift_parser

//--- main.swift

@main
struct Entry {
  static func main() {
    hi()
  }
}

//--- helper.swift

func hi() {}
