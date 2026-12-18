// RUN: %target-run-simple-swift
// RUN: %target-run-simple-swift(-Xfrontend -unavailable-decl-optimization=complete)

// REQUIRES: executable_test

enum Key: CodingKey {
    case a
    @available(*, unavailable) case b
}

guard Key(stringValue: "a") == .a else { fatalError() }
guard Key(stringValue: "b") == nil else { fatalError() }

enum StringKey: String, CodingKey {
    case x
    @available(*, unavailable) case y
}

guard StringKey(stringValue: "x") == .x else { fatalError() }
guard StringKey(stringValue: "y") == nil else { fatalError() }
guard StringKey(intValue: 0) == nil else { fatalError() }
guard StringKey(intValue: 1) == nil else { fatalError() }

enum IntKey: Int, CodingKey {
    case zero = 0
    @available(*, unavailable) case one = 1
}

guard IntKey(stringValue: "zero") == .zero else { fatalError() }
guard IntKey(stringValue: "one") == nil else { fatalError() }
guard IntKey(intValue: 0) == .zero else { fatalError() }
guard IntKey(intValue: 1) == nil else { fatalError() }

enum FutureKey: CodingKey {
    case present
    @available(macOS 99, iOS 99, tvOS 99, watchOS 99, visionOS 99, *)
    case future
}

guard FutureKey(stringValue: "present") == .present else { fatalError() }
if #available(macOS 99, iOS 99, tvOS 99, watchOS 99, visionOS 99, *) {
    guard FutureKey(stringValue: "future") == .future else { fatalError() }
} else {
    guard FutureKey(stringValue: "future") == nil else { fatalError() }
}

enum FutureIntKey: Int, CodingKey {
    case present = 0
    @available(macOS 99, iOS 99, tvOS 99, watchOS 99, visionOS 99, *)
    case future = 1
}

guard FutureIntKey(stringValue: "present") == .present else { fatalError() }
guard FutureIntKey(intValue: 0) == .present else { fatalError() }
if #available(macOS 99, iOS 99, tvOS 99, watchOS 99, visionOS 99, *) {
    guard FutureIntKey(stringValue: "future") == .future else { fatalError() }
    guard FutureIntKey(intValue: 1) == .future else { fatalError() }
} else {
    guard FutureIntKey(stringValue: "future") == nil else { fatalError() }
    guard FutureIntKey(intValue: 1) == nil else { fatalError() }
}
