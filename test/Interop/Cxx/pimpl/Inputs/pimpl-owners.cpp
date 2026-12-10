#include "pimpl-owners.h"

long itemRetains = 0;
long itemReleases = 0;
long liveItems = 0;
long liveSharedOwners = 0;

Item *Item::create(int value) {
  ++liveItems;
  Item *item = new Item();
  item->value = value;
  return item;
}

void Item::poke() const {}

void takeItem(Item *item) { item->poke(); }

void retainItem(Item *item) {
  ++itemRetains;
  ++item->refs;
}

void releaseItem(Item *item) {
  ++itemReleases;
  if (--item->refs == 0) {
    --liveItems;
    delete item;
  }
}

SharedOwner::SharedOwner() : swiftStorage(swift_shared_owner_allocate()) {
  ++liveSharedOwners;
}

SharedOwner::~SharedOwner() {
  swift_shared_owner_destroy(swiftStorage);
  --liveSharedOwners;
}

SharedOwner *SharedOwner::create() { return new SharedOwner(); }

void retainSharedOwner(SharedOwner *owner) { ++owner->refs; }

void releaseSharedOwner(SharedOwner *owner) {
  if (--owner->refs == 0)
    delete owner;
}

ImmortalOwner *ImmortalOwner::create() { return new ImmortalOwner(); }

void ImmortalOwner::destroy(ImmortalOwner *owner) { delete owner; }
