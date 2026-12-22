@_weakLinked import has_symbol_helper_clang

@inlinable public func inlinableQueryOfClangFunc() -> Bool {
  if #_hasSymbol(clangFunc(_:)) { return true }
  return false
}
