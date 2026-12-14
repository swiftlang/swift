class Chicken {}
extension Barn where U: Chicken {}
// error: no type for `U' can satisfy both `U : Chicken'
// and `U : Ungulate<T>'
