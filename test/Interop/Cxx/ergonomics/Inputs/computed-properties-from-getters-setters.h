#pragma once

#define SWIFT_COMPUTED_PROPERTY \
  __attribute__((swift_attr("import_computed_property")))

struct FirstRecordWithX {
  int getX() const SWIFT_COMPUTED_PROPERTY { return 42; }
};

struct SecondRecordWithXUsesFirst {
  int getX() const SWIFT_COMPUTED_PROPERTY { return 21; }

  const FirstRecordWithX * getY() const { return nullptr; }
};

struct Base {
  int val = 0;
  int getX() const SWIFT_COMPUTED_PROPERTY { return val; } // #base-getX
  void setX(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct Derived : Base {};

struct DerivedShadow : Base {
  int getX() const SWIFT_COMPUTED_PROPERTY { return 99; }
};

struct PrivateBaseDerived : private Base {};

// A field and a getter of the same name are both imported, so using the name
// is ambiguous.
struct DerivedField : Base {
  int x = 0; // #derived-field-x
};

struct FieldBase {
  int x = 0; // #field-base-x
};

struct GetterOverField : FieldBase {
  int getX() const SWIFT_COMPUTED_PROPERTY { return 1; } // #getter-over-field-getX
};

struct NameClash {
  int val = 0; // #name-clash-val
  int getVal() const SWIFT_COMPUTED_PROPERTY { return val; } // #name-clash-getVal
  void setVal(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct OutOfLine {
  int val = 0;
  int getX() const SWIFT_COMPUTED_PROPERTY;
  void setX(int v) SWIFT_COMPUTED_PROPERTY;
};
inline int OutOfLine::getX() const { return val; }
inline void OutOfLine::setX(int v) { val = v; }

struct OutOfLineDerived : OutOfLine {};

template <typename T>
struct Box {
  T val;
  T getItem() const SWIFT_COMPUTED_PROPERTY { return val; }
  void setItem(T v) SWIFT_COMPUTED_PROPERTY { val = v; }
};
using IntBox = Box<int>;

struct IntBoxDerived : Box<int> {};

struct TwoGetters {
  int val = 0;
  int getNum() SWIFT_COMPUTED_PROPERTY { return val; }
  int getNum() const SWIFT_COMPUTED_PROPERTY { return val; } // #two-getters-getNum
  void setNum(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct TwoSetters {
  int val = 0;
  int getNum() const SWIFT_COMPUTED_PROPERTY { return val; } // #two-setters-getNum
  void setNum(long v) SWIFT_COMPUTED_PROPERTY { val = static_cast<int>(v); }
  void setNum(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct SetterOnly {
  int val = 0;
  void setNum(int v) SWIFT_COMPUTED_PROPERTY { val = v; } // #setter-only-setNum
};

struct TypeMismatch {
  int getVal() const SWIFT_COMPUTED_PROPERTY { return 0; }
  void setVal(double) SWIFT_COMPUTED_PROPERTY {} // #type-mismatch-setVal
};

class PrivateSetter {
  int val = 0;
  void setVal(int v) SWIFT_COMPUTED_PROPERTY { val = v; }

public:
  int getVal() const SWIFT_COMPUTED_PROPERTY { return val; }
};

// setNum() returns a value, so it is not a setter, and 'num' is read-only.
struct NonVoidSetter {
  int value = 0;
  int getNum() const SWIFT_COMPUTED_PROPERTY { return value; }
  int setNum(int v) SWIFT_COMPUTED_PROPERTY { return value = v; }
};

class __attribute__((swift_attr("import_reference")))
      __attribute__((swift_attr("retain:immortal")))
      __attribute__((swift_attr("release:immortal"))) FRT {
public:
  int val = 2;
  static FRT *create() { return new FRT(); }

  virtual int getVirt() const SWIFT_COMPUTED_PROPERTY { return 1; }
  int getConcrete() const SWIFT_COMPUTED_PROPERTY { return val; }
  void setConcrete(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

class FRTSub : public FRT {};

// FRTOverride gets its own 'virt' property, which is preferred over FRT's.
class FRTOverride : public FRT {
public:
  static FRTOverride *create() { return new FRTOverride(); }

  int getVirt() const override SWIFT_COMPUTED_PROPERTY { return 3; }
};

inline FRT *asFRT(FRTOverride *o) { return o; }
