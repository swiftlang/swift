#ifndef TEST_INTEROP_CXX_PIMPL_INPUTS_PIMPL_PERSON_H
#define TEST_INTEROP_CXX_PIMPL_INPUTS_PIMPL_PERSON_H

#include <cstddef>

#include "swift/bridging"

/// A C++ value type with properties declared in Swift with `@Pimpl`. Its
/// constructors and destructor create, copy and free them through private
/// members implemented with `@cxx @implementation`. A move moves the pointer.
class SWIFT_PRIVATE_FILEID("PimplValueType/person.swift") SWIFT_SAFE Person {
public:
  explicit Person(int age);
  ~Person();

  Person(const Person &other);
  Person &operator=(const Person &other);

  Person(Person &&other) noexcept;
  Person &operator=(Person &&other) noexcept;

  void swap(Person &other) noexcept;
  bool hasStorage() const { return swiftStorage != nullptr; }

private:
  void initStorage(int age);
  void copyStorage(const Person &other);
  void destroyStorage();

  void *_Nullable swiftStorage SWIFT_UNSAFE = nullptr;
};

/// One pointer, however many properties Swift declares.
std::size_t personSize();

/// Copies `person` into a `std::vector` `rounds` times, then assigns and
/// moves, all in C++.
void copyInCxx(const Person &person, int rounds);

/// These copy and assign from a moved-from Person, which C++ allows, and
/// return whether the result has storage.
bool copyMovedFrom();
bool assignFromMovedFrom();

#endif
