// RUN: %target-typecheck-verify-swift -swift-version 6

struct Item {}
struct ResultItem {}
struct Group { let items: [Item] }
struct Row { let group: Group? }

func collect(_ rows: [Row]) -> [ResultItem] {
  rows.map { $0.group }.flatMap { $0?.items }
  // expected-error@-1 {{cannot convert value of type '[Item]?' to closure result type 'ResultItem?'}}
}

func collectItems(_ rows: [Row]) -> [Item] {
  rows.map { $0.group }.flatMap { $0?.items }
  // expected-error@-1 {{cannot convert value of type '[Item]?' to closure result type '[Item]'}}
}

func characters(_ strings: [String?]) -> [Character] {
  strings.map { $0 }.flatMap { ($0?.lowercased()) }
  // expected-error@-1 {{value of optional type 'String?' must be unwrapped to a value of type 'String'}}
  // expected-note@-2 {{coalesce using '??'}}
  // expected-note@-3 {{force-unwrap using '!'}}
}
