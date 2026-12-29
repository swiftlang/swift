#ifndef TEST_INTEROP_CXX_CXX_IMPL_VTABLE_MEMBERS_H
#define TEST_INTEROP_CXX_CXX_IMPL_VTABLE_MEMBERS_H

// The key function of every class is implemented in Swift. Unless noted, no
// other Swift code uses the class, because that would define the members too.

extern int destroyedBases;

struct DestructorBase {
  virtual ~DestructorBase() { ++destroyedBases; }
};

struct ImplicitDestructor : DestructorBase {
  // The key function.
  virtual int implicitKey() const;
};

struct DefaultedDestructor : DestructorBase {
  ~DefaultedDestructor() override = default;
  // The key function.
  virtual int defaultedKey() const;
};

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:immortal")))
__attribute__((swift_attr("release:immortal"))) ReferenceType : DestructorBase {
  // The key function.
  virtual int referenceKey() const;
};

// A virtual member of a class template, which the derived class inherits.

template <class T>
struct TemplateBase {
  T stored;

  virtual T inherited() const { return stored; }
};
struct TemplateDerived : TemplateBase<int> {
  // The key function.
  virtual int templateKey() const;
};

// An inline virtual method that calls inline functions.

template <class T>
T addOne(T value) {
  return value + 1;
}
inline int twice(int value) { return value * 2; }

struct InlineCalls {
  int stored;

  // The key function.
  virtual int inlineKey() const;
  virtual int calls() const { return twice(addOne(stored)); }
};

// The construction vtable of VirtualBaseUser<int> names a method that the
// derived class overrides.

struct VirtualBase {
  int base;
};
template <class T>
struct VirtualBaseUser : virtual VirtualBase {
  virtual T overridden() const { return 1; }
};
struct VirtualBaseDerived : VirtualBaseUser<int> {
  // The key function.
  virtual int virtualBaseKey() const;
  int overridden() const override { return 2; }
};

// A defaulted virtual assignment operator, and a field whose assignment
// operator it calls.

template <class T>
struct Assignable {
  T stored;

  Assignable &operator=(const Assignable &other) {
    stored = addOne(other.stored);
    return *this;
  }
};
struct DefaultedAssignment {
  Assignable<short> field;

  // The key function.
  virtual int assignmentKey() const;
  virtual DefaultedAssignment &operator=(const DefaultedAssignment &) = default;
};

// Swift also calls used(), before the vtable is emitted.
struct UsedAssignment {
  Assignable<char> field;

  // The key function.
  virtual int usedKey() const;
  virtual UsedAssignment &operator=(const UsedAssignment &) = default;
  int used() const { return 5; }
};

#endif // !TEST_INTEROP_CXX_CXX_IMPL_VTABLE_MEMBERS_H
