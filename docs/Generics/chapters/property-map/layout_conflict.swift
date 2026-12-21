struct Wrapper<T: AnyObject> {}

extension Wrapper where T == Int {}
// error: no type for 'T' can satisfy both `T : AnyObject'
// and `T == Int'
