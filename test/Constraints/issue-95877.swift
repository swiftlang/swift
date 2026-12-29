// RUN: %target-typecheck-verify-swift -swift-version 6

struct Message { let participantIDs: [Int] }
struct Variant { let messages: [Message] }
struct Turn { let selectedVariant: Variant? }

func history(_ turns: [Turn], id: Int) -> [Message] {
  turns.compactMap { $0.selectedVariant }
    .filter { $0.participantIDs.contains(id) } // expected-error {{value of type 'Variant' has no member 'participantIDs'}}
    .flatMap { $0.messages }
}

// The closure result can also be promoted to an optional.
func history(_ variants: [Variant], id: Int) -> [Message] {
  variants.compactMap { $0 }
    .filter { $0.participantIDs.contains(id) } // expected-error {{value of type 'Variant' has no member 'participantIDs'}}
    .flatMap { $0.messages }
}

func validHistory(_ turns: [Turn], id: Int) -> [Message] {
  turns.compactMap { $0.selectedVariant }
    .flatMap { $0.messages }
    .filter { $0.participantIDs.contains(id) }
}
