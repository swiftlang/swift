#include "pimpl-shared-member.h"

Node *Node::create(int id) { return new Node(id); }

void retainNode(Node *node) noexcept { ++node->refs; }

void releaseNode(Node *node) noexcept {
  if (--node->refs == 0)
    delete node;
}

void shareInCxx(Node *node, int rounds) {
  for (int i = 0; i < rounds; ++i)
    retainNode(node);
  for (int i = 0; i < rounds; ++i)
    releaseNode(node);
}

void noteDestroyed() noexcept {}
