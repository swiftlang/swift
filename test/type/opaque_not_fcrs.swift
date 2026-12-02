// RUN: %target-typecheck-verify-swift

protocol P<A> {
  associatedtype A: P
}

struct G<T>: P {
  typealias A = G<G<T>>
}

// expected-error@+2 {{cannot build rewrite system for opaque return type; rule length limit exceeded}}
// expected-note@+1 {{failed rewrite rule is τ_1_0.[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[concrete: G<G<G<G<G<G<G<G<G<G<G<G<G<G<τ_0_0>>>>>>>>>>>>>>] => τ_1_0.[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A].[P:A]}}
func f<T>() -> some P<G<T>> {
  return G<T>()
}