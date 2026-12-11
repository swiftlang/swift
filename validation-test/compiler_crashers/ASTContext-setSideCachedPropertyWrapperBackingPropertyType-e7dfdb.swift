// {"kind":"typecheck","signature":"swift::ASTContext::setSideCachedPropertyWrapperBackingPropertyType(swift::VarDecl*, swift::Type)","signatureAssert":"Assertion failed: (!getImpl().PropertyWrapperBackingVarTypes[var] || getImpl().PropertyWrapperBackingVarTypes[var]->isEqual(type)), function setSideCachedPropertyWrapperBackingPropertyType","signatureNext":"applySolutionToInitialization"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a
  extension Int: a
    @propertyWrapper struct b<c {
      init where c == Int
      var wrappedValue: c
    }
    struct d {
      @b  e: some a
