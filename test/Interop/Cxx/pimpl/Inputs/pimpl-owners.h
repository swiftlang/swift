#ifndef TEST_INTEROP_CXX_PIMPL_INPUTS_PIMPL_OWNERS_H
#define TEST_INTEROP_CXX_PIMPL_INPUTS_PIMPL_OWNERS_H

#include "swift/bridging"

// C++ reference types with Swift state behind a private `void *`
// (SWIFT_PRIVATE_FILEID).

struct Item;
void retainItem(Item *_Nonnull);
void releaseItem(Item *_Nonnull);

/// A shared reference for the owners' fields, counting its retains and
/// releases.
struct SWIFT_SHARED_REFERENCE(retainItem, releaseItem) Item {
  int refs = 1;
  int value = 0;

  static Item *_Nonnull create(int value) SWIFT_RETURNS_RETAINED;
  void poke() const;
};

void takeItem(Item *_Nonnull item);

extern long itemRetains;
extern long itemReleases;
extern long liveItems;

extern "C" {
// Implemented with `@c @implementation`.
void *_Nullable swift_shared_owner_allocate(void);
void swift_shared_owner_destroy(void *_Nullable storage);
}

class SharedOwner;
void retainSharedOwner(SharedOwner *_Nonnull);
void releaseSharedOwner(SharedOwner *_Nonnull);

/// A shared reference whose constructor and destructor call the C functions
/// above.
class SWIFT_SHARED_REFERENCE(retainSharedOwner, releaseSharedOwner)
    SWIFT_PRIVATE_FILEID("PimplForeignReference/owners.swift") SharedOwner {
public:
  static SharedOwner *_Nonnull create() SWIFT_RETURNS_RETAINED;

  int refs = 1;

private:
  SharedOwner();
  ~SharedOwner();
  friend void releaseSharedOwner(SharedOwner *_Nonnull);

  void *_Nullable swiftStorage = nullptr;
};

extern long liveSharedOwners;

/// An immortal reference, freed explicitly. Its constructor and destructor
/// call private members implemented with `@cxx @implementation`.
class SWIFT_IMMORTAL_REFERENCE
    SWIFT_PRIVATE_FILEID("PimplForeignReference/owners.swift") ImmortalOwner {
public:
  static ImmortalOwner *_Nonnull create();
  static void destroy(ImmortalOwner *_Nonnull owner);
  bool hasStorage() const { return swiftStorage != nullptr; }

private:
  ImmortalOwner() { initStorage(); }
  ~ImmortalOwner() { destroyStorage(); }
  void initStorage();
  void destroyStorage();

  void *_Nullable swiftStorage = nullptr;
};

#endif
