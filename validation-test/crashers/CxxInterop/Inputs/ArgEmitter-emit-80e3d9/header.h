struct Base {
  int *operator[](int index) const;
};

struct Derived : Base {};
