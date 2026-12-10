#ifndef TEST_INTEROP_CXX_CXX_IMPL_C_IMPLEMENTATION_H
#define TEST_INTEROP_CXX_CXX_IMPL_C_IMPLEMENTATION_H

// Functions with C++ language linkage, which only `@cxx` implements.

// expected-ordinary-note@+1{{'cxxLinkage' has C++ language linkage; declare it 'extern "C"' to implement it with '@c'}}
int cxxLinkage(int x);
// expected-ordinary-note@+1{{'cxxNamed' has C++ language linkage; declare it 'extern "C"' to implement it with '@c'}}
int cxxNamed(int x);
// expected-ordinary-note@+1{{'cxxAttrOrder' has C++ language linkage; declare it 'extern "C"' to implement it with '@c'}}
int cxxAttrOrder(int x);

// expected-ordinary-note@+1{{'cxxOverloaded' has C++ language linkage; declare it 'extern "C"' to implement it with '@c'}}
int cxxOverloaded(int x);
// expected-ordinary-note@+1{{'cxxOverloaded' has C++ language linkage; declare it 'extern "C"' to implement it with '@c'}}
int cxxOverloaded(double x);

// expected-ordinary-note@+1{{'cxxConstRef' has C++ language linkage; declare it 'extern "C"' to implement it with '@c'}}
int cxxConstRef(const int &x);
// expected-ordinary-note@+1{{'cxxMutableRef' has C++ language linkage; declare it 'extern "C"' to implement it with '@c'}}
void cxxMutableRef(int &x);

// expected-ordinary-note@+1{{'cxxWrongType' has C++ language linkage; declare it 'extern "C"' to implement it with '@c'}}
int cxxWrongType(int x);

// expected-ordinary-note@+1{{'cxxCDecl' has C++ language linkage; declare it 'extern "C"' to implement it with '@_cdecl'}}
int cxxCDecl(int x);
// expected-ordinary-note@+1{{'cxxEarlyAdopter' has C++ language linkage; declare it 'extern "C"' to implement it with '@_cdecl'}}
int cxxEarlyAdopter(int x);

// expected-objc-note@+1{{'cxxObjC' has C++ language linkage; declare it 'extern "C"' to implement it with '@objc'}}
int cxxObjC(int x);

extern "C" {
// expected-ordinary-note@+1{{'cxxInsideExternC' has C++ language linkage; declare it 'extern "C"' to implement it with '@c'}}
extern "C++" int cxxInsideExternC(int x);
}

// Members, which `@c` cannot implement whatever their linkage.

namespace CImplementationNamespace {
int namespaceMember(int x);
}

struct CImplementationRecord {
  int method(int x) const;
};

// Functions with C language linkage, which `@c` implements.

extern "C" int cLinkage(int x);

extern "C" {
int cLinkageInBlock(int x);
int cLinkageCDecl(int x);
int cLinkageObjC(int x);
int cLinkageWrongType(int x);
}

#endif // TEST_INTEROP_CXX_CXX_IMPL_C_IMPLEMENTATION_H
