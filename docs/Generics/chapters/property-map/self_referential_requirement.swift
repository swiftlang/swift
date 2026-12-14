struct G<T> {}

extension G where T == G<T> {}
// error: cannot build rewrite system for generic signature;
// concrete type nesting limit exceeded
