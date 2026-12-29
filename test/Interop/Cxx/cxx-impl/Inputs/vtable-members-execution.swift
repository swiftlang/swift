import VtableMembers

// Uses the class before its vtable is emitted.
public func callsUsed(_ object: UnsafePointer<UsedAssignment>) -> Int32 {
  return object.pointee.used()
}

extension ImplicitDestructor {
  // virtual int ImplicitDestructor::implicitKey() const;
  @unsafe @cxx @implementation
  public func implicitKey() -> Int32 { return 1 }
}

extension DefaultedDestructor {
  // virtual int DefaultedDestructor::defaultedKey() const;
  @unsafe @cxx @implementation
  public func defaultedKey() -> Int32 { return 2 }
}

extension ReferenceType {
  // virtual int ReferenceType::referenceKey() const;
  @cxx @implementation
  public func referenceKey() -> Int32 { return 3 }
}

extension TemplateDerived {
  // virtual int TemplateDerived::templateKey() const;
  @unsafe @cxx @implementation
  public func templateKey() -> Int32 { return 4 }
}

extension InlineCalls {
  // virtual int InlineCalls::inlineKey() const;
  @unsafe @cxx @implementation
  public func inlineKey() -> Int32 { return 5 }
}

extension VirtualBaseDerived {
  // virtual int VirtualBaseDerived::virtualBaseKey() const;
  @unsafe @cxx @implementation
  public func virtualBaseKey() -> Int32 { return 6 }
}

extension DefaultedAssignment {
  // virtual int DefaultedAssignment::assignmentKey() const;
  @unsafe @cxx @implementation
  public func assignmentKey() -> Int32 { return 7 }
}

extension UsedAssignment {
  // virtual int UsedAssignment::usedKey() const;
  @unsafe @cxx @implementation
  public func usedKey() -> Int32 { return 8 }
}
