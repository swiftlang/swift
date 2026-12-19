#ifndef TEST_INTEROP_CXX_PIMPL_INPUTS_PIMPL_SHARED_MEMBER_H
#define TEST_INTEROP_CXX_PIMPL_INPUTS_PIMPL_SHARED_MEMBER_H

#include "swift/bridging"

class Node;
void retainNode(Node *_Nonnull) noexcept;
void releaseNode(Node *_Nonnull) noexcept;

/// A shared reference whose constructor and destructor call private members
/// implemented with `@cxx @implementation`.
class SWIFT_SHARED_REFERENCE(retainNode, releaseNode)
    SWIFT_PRIVATE_FILEID("PimplNode/node.swift") Node {
public:
  static Node *_Nonnull create(int id) SWIFT_RETURNS_RETAINED;
  bool hasStorage() const { return swiftStorage != nullptr; }

private:
  explicit Node(int id) { initStorage(id); }
  ~Node() { destroyStorage(); }
  void initStorage(int id);
  void destroyStorage();
  friend void releaseNode(Node *_Nonnull) noexcept;

  friend void retainNode(Node *_Nonnull) noexcept;

  int refs = 1;
  void *_Nullable swiftStorage = nullptr;
};

/// Retains and releases `node` `rounds` times, in C++.
void shareInCxx(Node *_Nonnull node, int rounds);

/// Does nothing, out of line, so the optimizer can't see into it.
void noteDestroyed() noexcept;

#endif
