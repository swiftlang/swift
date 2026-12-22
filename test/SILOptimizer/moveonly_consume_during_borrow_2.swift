// RUN: %target-swift-frontend -emit-sil -verify %s

struct Box<Wrapped: ~Copyable>: ~Copyable { }

struct Tree<Element> {
  struct Node: ~Copyable{
    typealias Link = Box<Self>?
    var left: Link
  }
}

extension Tree.Node {
    consuming func balance() -> Self { // expected-error 2 {{'self' used after consume}}
        switch left {
        case nil:
          return self // expected-note{{consumed here}}
        case .some(let box): // expected-warning{{immutable value 'box' was never used; consider replacing with '_' or removing it}}
          return self // expected-note{{consumed here}}
        }
    } // expected-note 2 {{used here}}
}

// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -verify %s
