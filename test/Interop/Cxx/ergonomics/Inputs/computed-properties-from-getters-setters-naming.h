#ifndef SWIFT_COMPUTED_PROPERTIES_FROM_GETTERS_SETTERS_NAMING_H
#define SWIFT_COMPUTED_PROPERTIES_FROM_GETTERS_SETTERS_NAMING_H

#define SWIFT_COMPUTED_PROPERTY \
  __attribute__((swift_attr("import_computed_property")))

struct VoidGetter {
  void getX() SWIFT_COMPUTED_PROPERTY;
  void setX(int) SWIFT_COMPUTED_PROPERTY;
};

struct VoidSetterNoName {
  void set() SWIFT_COMPUTED_PROPERTY;
};

struct IllegalIntReturnSetter {
  int setX(int) SWIFT_COMPUTED_PROPERTY;
};

struct TwoParameterSetter {
  void setX(int, int) SWIFT_COMPUTED_PROPERTY;
};

struct NoNameSetter {
  void set(int) SWIFT_COMPUTED_PROPERTY;
};

struct NoNameVoidGetter {
  void get() SWIFT_COMPUTED_PROPERTY;
};

struct LongNameAllLower {
  int value = 42;
  int getfoo() const SWIFT_COMPUTED_PROPERTY { return value; }
  void setfoo(int v) SWIFT_COMPUTED_PROPERTY { value = v; }
};

struct LongNameAllUpper {
  int value = 42;
  int getFOO() const SWIFT_COMPUTED_PROPERTY { return value; }
  void setFOO(int v) SWIFT_COMPUTED_PROPERTY { value = v; }
};

struct UpperCaseMix {
    int value = 42;
    int getFoo() const SWIFT_COMPUTED_PROPERTY { return value; }
    void SetFoo(int v) SWIFT_COMPUTED_PROPERTY { value = v; }
};

struct UpperCaseGetterSetter {
    int value = 42;
    int GetFoo() const SWIFT_COMPUTED_PROPERTY { return value; }
    void SetFoo(int v) SWIFT_COMPUTED_PROPERTY { value = v; }
};

struct GetterOnly {
  int getFoo() const SWIFT_COMPUTED_PROPERTY { return 42; }
};

struct NoNameUpperGetter {
  int Getter() SWIFT_COMPUTED_PROPERTY;
};

struct NotypeSetter {
  void setX() SWIFT_COMPUTED_PROPERTY;
};

struct IntGetterSetter {
  int val = 42;
  int getX() const SWIFT_COMPUTED_PROPERTY { return val; }
  void setX(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct IntGetterSetterSnakeCaseUpper {
  int val;
  int Get_X() const SWIFT_COMPUTED_PROPERTY { return val; }
  void Set_X(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

// We should  deprecate methods when we transform them successfully (telling
// users to use
//  the computed properties instead) rdar://89452854.
struct IntGetterSetterSnakeCase {
  int val;
  int get_x() const SWIFT_COMPUTED_PROPERTY { return val; }
  void set_x(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct GetterHasArg {
  int getX(int v) const SWIFT_COMPUTED_PROPERTY;
  void setX(int v) SWIFT_COMPUTED_PROPERTY;
};

struct GetterSetterIsUpper {
  int val;
  int GETX() const SWIFT_COMPUTED_PROPERTY { return val; }
  void SETX(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct HasXAndY {
  int val;
  int GetXAndY() const SWIFT_COMPUTED_PROPERTY { return val; }
  void SetXAndY(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct AllUpper {
  int val;
  int GETFOOANDBAR() const SWIFT_COMPUTED_PROPERTY { return val; }
  void SETFOOANDBAR(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct BothUpper {
  int val;
  int getFOOAndBAR() const SWIFT_COMPUTED_PROPERTY { return val; }
  void setFOOAndBAR(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct FirstUpper {
  int val;
  int getFOOAndBar() const SWIFT_COMPUTED_PROPERTY { return val; }
  void setFOOAndBar(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct NonConstGetter {
  int val;
  int getX() SWIFT_COMPUTED_PROPERTY { return val; }
  void setX(int v) SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct ConstSetter {
  mutable int val;
  int getX() const SWIFT_COMPUTED_PROPERTY { return val; }
  void setX(int v) const SWIFT_COMPUTED_PROPERTY { val = v; }
};

struct MultipleArgsSetter {
  int getX() const SWIFT_COMPUTED_PROPERTY;
  void setX(int a, int b) SWIFT_COMPUTED_PROPERTY;
};

struct __attribute__((swift_attr("import_unsafe"))) NonTrivial {
  int value = 42;
  ~NonTrivial() {}
};

struct PtrGetterSetter {
  int value = 42;
  int *getX() __attribute__((swift_attr("import_unsafe")))
      SWIFT_COMPUTED_PROPERTY {
    return &value;
  }
  void setX(int *v) SWIFT_COMPUTED_PROPERTY { value = *v; }
};

struct RefGetterSetter {
  int value = 42;
  const int &getX() __attribute__((swift_attr("import_unsafe")))
      SWIFT_COMPUTED_PROPERTY {
    return value;
  }
  void setX(const int &v) SWIFT_COMPUTED_PROPERTY { value = v; }
};

struct ConstRefSetter {
  int value = 42;
  int getX() const SWIFT_COMPUTED_PROPERTY { return value; }
  void setX(const int &v) SWIFT_COMPUTED_PROPERTY { value = v; }
};

struct MutableRefSetter {
  int value = 42;
  int getX() const SWIFT_COMPUTED_PROPERTY { return value; }
  void setX(int &v) SWIFT_COMPUTED_PROPERTY { value = v; }
};

struct NonTrivialGetterSetter {
  NonTrivial value = {42};
  NonTrivial getX() SWIFT_COMPUTED_PROPERTY { return value; }
  void setX(NonTrivial v) SWIFT_COMPUTED_PROPERTY { value = v; }
};

struct DifferentTypes {
  NonTrivial value = {42};
  NonTrivial getX() SWIFT_COMPUTED_PROPERTY { return value; }
  void setX(int v) SWIFT_COMPUTED_PROPERTY { value = {v}; }
};

struct UTF8Str {
  int value = 42;
  int getUTF8Str() const SWIFT_COMPUTED_PROPERTY { return value; }
  void setUTF8Str(int v) SWIFT_COMPUTED_PROPERTY { value = v; }
};

struct MethodWithSameName {
  int value();
  int getValue() const SWIFT_COMPUTED_PROPERTY;
  void setValue(int i) SWIFT_COMPUTED_PROPERTY;
};

struct PropertyWithSameName {
  int value;
  int getValue() const SWIFT_COMPUTED_PROPERTY;
  void setValue(int i) SWIFT_COMPUTED_PROPERTY;
};

class PrivatePropertyWithSameName {
  int value;

public:
  int getValue() const SWIFT_COMPUTED_PROPERTY;
  void setValue(int i) SWIFT_COMPUTED_PROPERTY;
};

struct SnakeCaseGetterSetter {
  int value = 42;
  int get_foo() const SWIFT_COMPUTED_PROPERTY { return value; };
  void set_foo(int v) SWIFT_COMPUTED_PROPERTY { value = v; };
};

struct SnakeCaseUTF8Str {
  int value = 42;
  int get_utf8_string() const SWIFT_COMPUTED_PROPERTY { return value; };
  void set_utf8_string(int v) SWIFT_COMPUTED_PROPERTY { value = v; };
};

struct SnakeCaseTrailing {
  int value = 42;
  int get_x_() const SWIFT_COMPUTED_PROPERTY { return value; };
  void set_x_(int v) SWIFT_COMPUTED_PROPERTY { value = v; } ;
};

struct SnakeCaseMixed {
  int value = 42;
  int Get_URL_Value() const SWIFT_COMPUTED_PROPERTY { return value; }
  void Set_URL_Value(int v) SWIFT_COMPUTED_PROPERTY { value = v; }
};

#endif // SWIFT_COMPUTED_PROPERTIES_FROM_GETTERS_SETTERS_NAMING_H
