struct MyCStruct {
  int x;
};

enum MyCEnum {
  MCE_One, MCE_Two
};

enum MyCFixedEnum : unsigned {
  MCFE_One, MCFE_Two
};

struct MyCStructWithArrays {
  int scalar;
  int array[2];
  int matrix[2][3];
  struct MyCStruct structs[2];
  const char *strings[2];
};
