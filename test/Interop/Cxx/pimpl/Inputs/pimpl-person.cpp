#include "pimpl-person.h"

#include <utility>
#include <vector>

Person::Person(int age) { initStorage(age); }

Person::~Person() { destroyStorage(); }

Person::Person(const Person &other) { copyStorage(other); }

Person &Person::operator=(const Person &other) {
  Person copy(other);
  swap(copy);
  return *this;
}

Person::Person(Person &&other) noexcept
    : swiftStorage(std::exchange(other.swiftStorage, nullptr)) {}

Person &Person::operator=(Person &&other) noexcept {
  Person moved(std::move(other));
  swap(moved);
  return *this;
}

void Person::swap(Person &other) noexcept {
  std::swap(swiftStorage, other.swiftStorage);
}

std::size_t personSize() { return sizeof(Person); }

void copyInCxx(const Person &person, int rounds) {
  std::vector<Person> copies;
  for (int i = 0; i < rounds; ++i)
    copies.push_back(person);
  Person other(7);
  other = copies.back();
  other = Person(8);
}

bool copyMovedFrom() {
  Person person(1);
  Person moved(std::move(person));
  Person copy(person);
  return copy.hasStorage();
}

bool assignFromMovedFrom() {
  Person person(1);
  Person moved(std::move(person));
  Person other(2);
  other = person;
  return other.hasStorage();
}
