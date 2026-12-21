//===--- ASTNode.cpp - Swift Language ASTs --------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2017 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// This file implements the ASTNode, which is a union of Stmt, Expr, and Decl.
//
//===----------------------------------------------------------------------===//

#include "swift/AST/ASTNode.h"
#include "swift/AST/Decl.h"
#include "swift/AST/Expr.h"
#include "swift/AST/Stmt.h"
#include "swift/AST/Pattern.h"
#include "swift/AST/TypeRepr.h"
#include "swift/Basic/SourceLoc.h"
#include "swift/Parse/Token.h"

using namespace swift;

SourceRange ASTNode::getSourceRange() const {
  if (const auto *E = llvm::dyn_cast<Expr *>(*this))
    return E->getSourceRange();
  if (const auto *S = llvm::dyn_cast<Stmt *>(*this))
    return S->getSourceRange();
  if (const auto *D = llvm::dyn_cast<Decl *>(*this))
    return D->getSourceRange();
  if (const auto *P = llvm::dyn_cast<Pattern *>(*this))
    return P->getSourceRange();
  if (const auto *T = llvm::dyn_cast<TypeRepr *>(*this))
    return T->getSourceRange();
  if (const auto *C = llvm::dyn_cast<StmtConditionElement *>(*this))
    return C->getSourceRange();
  if (const auto *I = llvm::dyn_cast<CaseLabelItem *>(*this)) {
    return I->getSourceRange();
  }
  assert(!isNull() && "Null ASTNode doesn't have a source range");
  llvm_unreachable("unsupported AST node");
}

/// Return the location of the start of the statement.
SourceLoc ASTNode::getStartLoc() const {
  return getSourceRange().Start;
}

/// Return the location of the end of the statement.
SourceLoc ASTNode::getEndLoc() const {
  return getSourceRange().End;
}

DeclContext *ASTNode::getAsDeclContext() const {
  if (auto *E = dyn_cast_if_present<Expr *>(*this)) {
    if (isa<AbstractClosureExpr>(E))
      return static_cast<AbstractClosureExpr*>(E);
  } else if (isa<Stmt *>(*this)) {
    return nullptr;
  } else if (auto *D = dyn_cast_if_present<Decl *>(*this)) {
    if (isa<DeclContext>(D))
      return cast<DeclContext>(D);
  } else if (getOpaqueValue())
    llvm_unreachable("unsupported AST node");
  return nullptr;
}

bool ASTNode::isImplicit() const {
  if (const auto *E = llvm::dyn_cast<Expr *>(*this))
    return E->isImplicit();
  if (const auto *S = llvm::dyn_cast<Stmt *>(*this))
    return S->isImplicit();
  if (const auto *D = llvm::dyn_cast<Decl *>(*this))
    return D->isImplicit();
  if (const auto *P = llvm::dyn_cast<Pattern *>(*this))
    return P->isImplicit();
  if (isa<TypeRepr *>(*this))
    return false;
  if (isa<StmtConditionElement *>(*this))
    return false;
  if (isa<CaseLabelItem *>(*this))
    return false;
  llvm_unreachable("unsupported AST node");
}

void ASTNode::walk(ASTWalker &Walker) {
  if (auto *E = llvm::dyn_cast<Expr *>(*this))
    E->walk(Walker);
  else if (auto *S = llvm::dyn_cast<Stmt *>(*this))
    S->walk(Walker);
  else if (auto *D = llvm::dyn_cast<Decl *>(*this))
    D->walk(Walker);
  else if (auto *P = llvm::dyn_cast<Pattern *>(*this))
    P->walk(Walker);
  else if (auto *T = llvm::dyn_cast<TypeRepr *>(*this))
    T->walk(Walker);
  else if (auto *C = llvm::dyn_cast<StmtConditionElement *>(*this))
    C->walk(Walker);
  else if (auto *I = llvm::dyn_cast<CaseLabelItem *>(*this)) {
    if (auto *P = I->getPattern())
      P->walk(Walker);

    if (auto *G = I->getGuardExpr())
      G->walk(Walker);
  } else
    llvm_unreachable("unsupported AST node");
}

void ASTNode::dump(raw_ostream &OS, unsigned Indent) const {
  if (isNull())
    OS << "(null)";
  else if (auto S = llvm::dyn_cast<Stmt *>(*this))
    S->dump(OS, /*context=*/nullptr, Indent);
  else if (auto E = llvm::dyn_cast<Expr *>(*this))
    E->dump(OS, Indent);
  else if (auto D = llvm::dyn_cast<Decl *>(*this))
    D->dump(OS, Indent);
  else if (auto P = llvm::dyn_cast<Pattern *>(*this))
    P->dump(OS, Indent);
  else if (auto T = llvm::dyn_cast<TypeRepr *>(*this))
    T->print(OS);
  else if (isa<StmtConditionElement *>(*this))
    OS.indent(Indent) << "(statement condition)";
  else if (isa<CaseLabelItem *>(*this)) {
    OS.indent(Indent) << "(case label item)";
  } else
    llvm_unreachable("unsupported AST node");
}

void ASTNode::dump() const {
  dump(llvm::errs());
  llvm::errs() << '\n';
}

StringRef swift::getTokenText(tok kind) {
  switch(kind) {
#define KEYWORD(KW) case tok::kw_##KW: return #KW;
#define POUND_KEYWORD(KW) case tok::pound_##KW: return "#"#KW;
#define PUNCTUATOR(PUN, TEXT) case tok::PUN: return TEXT;
#include "swift/AST/TokenKinds.def"
  default: return StringRef();
  }
}

#define FUNC(T)                                                                \
  bool ASTNode::is##T(T##Kind Kind) const {                                    \
    if (!isa<T *>(*this))                                                      \
      return false;                                                            \
    return cast<T *>(*this)->getKind() == Kind;                                \
  }
FUNC(Stmt)
FUNC(Expr)
FUNC(Decl)
FUNC(Pattern)
#undef FUNC

SourceRange swift::getUnexpandedMacroRange(const SourceManager &SM,
                                           SourceRange range) {
  unsigned bufferID = SM.findBufferContainingLoc(range.Start);
  SourceRange outerRange;
  while (const auto *info = SM.getGeneratedSourceInfo(bufferID)) {
    switch (info->kind) {
#define MACRO_ROLE(Name, Description)                                          \
  case GeneratedSourceInfo::Name##MacroExpansion:
#include "swift/Basic/MacroRoles.def"
      if (auto *customAttr = info->attachedMacroCustomAttr)
        outerRange = customAttr->getRange();
      else
        outerRange =
            ASTNode::getFromOpaqueValue(info->astNode).getSourceRange();
      bufferID = SM.findBufferContainingLoc(outerRange.Start);
      continue;
    case GeneratedSourceInfo::SyntheticMacro:
      outerRange = SourceRange(info->originalSourceRange.getStart());
      bufferID = SM.findBufferContainingLoc(outerRange.Start);
      continue;
    case GeneratedSourceInfo::ReplacedFunctionBody:
    case GeneratedSourceInfo::PrettyPrinted:
    case GeneratedSourceInfo::DefaultArgument:
    case GeneratedSourceInfo::AttributeFromClang:
      return SourceRange();
    }
  }
  return outerRange;
}

SourceLoc swift::getLocInOutermostSourceFile(const SourceManager &SM,
                                             SourceLoc loc) {
  auto outermostLoc = loc;
  auto bufferID = SM.findBufferContainingLoc(outermostLoc);

  // Walk up the macro expansion buffer tree to the outermost
  // source file.
  while (auto generated = SM.getGeneratedSourceInfo(bufferID)) {
    auto node = ASTNode::getFromOpaqueValue(generated->astNode);
    outermostLoc = node.getStartLoc();
    bufferID = SM.findBufferContainingLoc(outermostLoc);
  }

  return outermostLoc;
}
