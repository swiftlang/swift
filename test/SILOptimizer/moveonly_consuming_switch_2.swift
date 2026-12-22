// RUN: %target-swift-frontend -emit-sil -verify %s

struct Box: ~Copyable {
    let ptr: UnsafeMutablePointer<Int>
    deinit { print("butt") }
}

enum List<Element>: ~Copyable {
    case end
    case more(Element, Box)
}

extension List {
    init() {
        self = .end
    }

    mutating func pop() -> Element {
        switch consume self {
        case .more(let element, let box): // expected-warning{{immutable value 'box' was never used; consider replacing with '_' or removing it}}
            self = .end
            return element
        case .end: fatalError()
        }
    }
}

// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -verify %s
