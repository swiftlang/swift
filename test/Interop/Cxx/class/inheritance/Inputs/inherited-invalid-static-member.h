class Incomplete;

struct Base {
  static Incomplete member;
  int field;
};

struct Derived : Base {};
