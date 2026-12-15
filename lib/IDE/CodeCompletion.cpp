//===--- CodeCompletion.cpp - Code completion implementation --------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2018 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "swift/IDE/CodeCompletion.h"
#include "CodeCompletionResultBuilder.h"
#include "ReadyForTypeCheckingCallback.h"
#include "swift/AST/ASTPrinter.h"
#include "swift/AST/ASTWalker.h"
#include "swift/AST/ImportCache.h"
#include "swift/AST/LazyResolver.h"
#include "swift/AST/NameLookup.h"
#include "swift/AST/ProtocolConformance.h"
#include "swift/AST/SourceFile.h"
#include "swift/AST/USRGeneration.h"
#include "swift/Basic/Defer.h"
#include "swift/Basic/LLVM.h"
#include "swift/ClangImporter/ClangImporter.h"
#include "swift/ClangImporter/ClangModule.h"
#include "swift/IDE/AfterPoundExprCompletion.h"
#include "swift/IDE/ArgumentCompletion.h"
#include "swift/IDE/CodeCompletionCache.h"
#include "swift/IDE/CodeCompletionConsumer.h"
#include "swift/IDE/CodeCompletionResultPrinter.h"
#include "swift/IDE/CompletionLookup.h"
#include "swift/IDE/CompletionOverrideLookup.h"
#include "swift/IDE/ExprCompletion.h"
#include "swift/IDE/KeyPathCompletion.h"
#include "swift/IDE/PostfixCompletion.h"
#include "swift/IDE/TypeCheckCompletionCallback.h"
#include "swift/IDE/UnresolvedMemberCompletion.h"
#include "swift/IDE/Utils.h"
#include "swift/Parse/IDEInspectionCallbacks.h"
#include "swift/Sema/IDETypeChecking.h"
#include "swift/Subsystems.h"
#include "clang/AST/ASTContext.h"
#include "clang/AST/Decl.h"
#include "clang/Basic/Module.h"
#include "clang/UnifiedSymbolResolution/USRGeneration.h"
#include "llvm/ADT/StringRef.h"
#include "llvm/Support/Compiler.h"
#include "llvm/Support/SaveAndRestore.h"
#include <string>

using namespace swift;
using namespace ide;

std::string swift::ide::removeCodeCompletionTokens(
    StringRef Input, StringRef TokenName, unsigned *CompletionOffset) {
  assert(TokenName.size() >= 1);

  *CompletionOffset = ~0U;

  std::string CleanFile;
  CleanFile.reserve(Input.size());
  const std::string Token = std::string("#^") + TokenName.str() + "^#";

  for (const char *Ptr = Input.begin(), *End = Input.end();
       Ptr != End; ++Ptr) {
    const char C = *Ptr;
    if (C == '#' && Ptr <= End - Token.size() &&
        StringRef(Ptr, Token.size()) == Token) {
      Ptr += Token.size() - 1;
      *CompletionOffset = CleanFile.size();
      CleanFile += '\0';
      continue;
    }
    if (C == '#' && Ptr <= End - 2 && Ptr[1] == '^') {
      do {
        ++Ptr;
      } while (Ptr < End && *Ptr != '#');
      if (Ptr == End)
        break;
      continue;
    }
    CleanFile += C;
  }
  return CleanFile;
}

namespace {

/// What the parser determined about the code completion position: the kind
/// of completion, and the AST nodes and syntactic facts that
/// \c CodeCompletionPerformer needs to produce the results.
struct CodeCompletionDescriptor {
  CompletionKind Kind = CompletionKind::None;

  /// The declaration context to perform the completion in.
  DeclContext *CurDeclContext = nullptr;

  /// The declaration parsed during delayed parsing that contains the
  /// completion position, if any.
  Decl *ParsedDecl = nullptr;

  /// The code completion expression for completions that type check an
  /// expression.
  CodeCompletionExpr *CodeCompleteTokenExpr = nullptr;

  /// The expression the completion is performed on, e.g. the base of a member
  /// access or the key path being completed.
  Expr *ParsedExpr = nullptr;

  /// The type the completion is performed on, for type member completions.
  TypeLoc ParsedTypeLoc;

  /// When the code completion token occurs in a custom attribute, the attribute
  /// it occurs in. Used so we can complete inside the attribute even if it's
  /// not attached to the AST, e.g. because there is no var decl it could be
  /// attached to.
  CustomAttr *AttrWithCompletion = nullptr;

  /// For completions after '.' in an import declaration, the submodule names
  /// of the imported module and whether each of them is loaded.
  std::vector<std::pair<std::string, bool>> SubModuleNameVisibilityPairs;

  /// For completions in an attribute argument, the attribute kind, the index
  /// of the argument and whether it has a label.
  ParameterizedDeclAttributeKind AttrKind = {};
  int AttrParamIndex = 0;
  bool AttrParamHasLabel = false;

  /// For completions at the beginning of a declaration attribute, whether the
  /// declaration is in SIL, and the kind of the declaration the attribute is
  /// attached to.
  bool IsInSil = false;
  std::optional<DeclKind> AttTargetDK;

  /// For completions in a precedence group, which part of it is completed.
  CodeCompletionCallbacks::PrecedenceGroupCompletionKind PrecedenceGroupKind =
      {};

  /// Whether the completion position is inside a \c #selector expression.
  bool IsInsideObjCSelector = false;

  /// For postfix expression completions, whether there is a space between the
  /// expression and the completion position.
  bool HasSpace = false;

  /// For completions after '#' and statement label completions, the kind of
  /// the enclosing statement.
  std::optional<StmtKind> ParentStmtKind;

  /// Keywords already written before the completion position, e.g. in a
  /// declaration introducer or an effects specifier list.
  SmallVector<StringRef, 3> ParsedKeywords;

  /// The location of the '.' preceding the completion position, if any.
  SourceLoc DotLoc;

  /// For completions at the beginning of a type member, the location of the
  /// declaration introducer.
  SourceLoc IntroducerLoc;
};

/// Produces code completion results for a \c CodeCompletionDescriptor.
class CodeCompletionPerformer {
  CodeCompletionContext &CompletionContext;
  CodeCompletionConsumer &Consumer;
  ASTContext &Context;
  CodeCompletionDescriptor Desc;

public:
  CodeCompletionPerformer(CodeCompletionContext &CompletionContext,
                          CodeCompletionConsumer &Consumer, ASTContext &Context,
                          CodeCompletionDescriptor Desc)
      : CompletionContext(CompletionContext), Consumer(Consumer),
        Context(Context), Desc(std::move(Desc)) {}

  void perform();

private:
  /// \returns true on success, false on failure.
  bool typecheckParsedType();

  void addKeywords(CodeCompletionResultSink &Sink, bool MaybeFuncBody);

  void typeCheckWithLookup(TypeCheckCompletionCallback &Lookup,
                           SourceLoc CompletionLoc);
  void postfixCompletion(SourceLoc CompletionLoc, bool MaybeFuncBody);
  void unresolvedMemberCompletion(SourceLoc CompletionLoc, bool MaybeFuncBody);
  void keyPathExprCompletion(SourceLoc CompletionLoc, bool MaybeFuncBody);
  void callCompletion(SourceLoc CompletionLoc, bool MaybeFuncBody);
  void globalCompletion(SourceLoc CompletionLoc, bool MaybeFuncBody);
  void afterPoundCompletion(SourceLoc CompletionLoc, bool MaybeFuncBody);
};

/// Records the \c CodeCompletionDescriptor while the parser parses the code
/// completion token, and passes it to \c CodeCompletionPerformer when the AST
/// is ready for type checking.
class CodeCompletionCallbacksImpl : public CodeCompletionCallbacks,
                                    public ReadyForTypeCheckingCallback {
  CodeCompletionContext &CompletionContext;
  CodeCompletionConsumer &Consumer;
  CodeCompletionDescriptor Desc;

  bool AttTargetIsIndependent = false;

public:
  CodeCompletionCallbacksImpl(Parser &P,
                              CodeCompletionContext &CompletionContext,
                              CodeCompletionConsumer &Consumer)
      : CodeCompletionCallbacks(P), CompletionContext(CompletionContext),
        Consumer(Consumer) {}

  void setAttrTargetDeclKind(std::optional<DeclKind> DK) override {
    if (DK == DeclKind::PatternBinding)
      DK = DeclKind::Var;
    else if (DK == DeclKind::Param)
      // For params, consider the attribute is always for the decl.
      AttTargetIsIndependent = false;

    if (!AttTargetIsIndependent)
      Desc.AttTargetDK = DK;
  }

  void setCompletingInAttribute(CustomAttr *Attr) override {
    Desc.AttrWithCompletion = Attr;
    Desc.CurDeclContext = P.CurDeclContext;
  }

  void completeDotExpr(CodeCompletionExpr *E, SourceLoc DotLoc) override;
  void completeStmtOrExpr(CodeCompletionExpr *E) override;
  void completePostfixExprBeginning(CodeCompletionExpr *E) override;
  void completeForEachSequenceBeginning(CodeCompletionExpr *E) override;
  void completeForEachInKeyword() override;
  void completePostfixExpr(CodeCompletionExpr *E, bool hasSpace) override;
  void completeExprKeyPath(KeyPathExpr *KPE, SourceLoc DotLoc) override;

  void completeTypePossibleFunctionParamBeginning() override;
  void completeTypeDeclResultBeginning() override;
  void completeTypeBeginning() override;
  void completeTypeSimpleOrComposition() override;
  void completeTypeSimpleBeginning() override;
  void completeTypeSimpleWithDot(TypeRepr *TR) override;
  void completeTypeSimpleWithoutDot(TypeRepr *TR) override;
  void completeTypeSimpleInverted() override;

  void completeCaseStmtKeyword() override;
  void completeCaseStmtBeginning(CodeCompletionExpr *E) override;
  void completeDeclAttrBeginning(bool Sil, bool isIndependent) override;
  void completeDeclAttrParam(ParameterizedDeclAttributeKind DK, int Index,
                             bool HasLabel) override;
  void completeEffectsSpecifier(bool hasAsync, bool hasThrows) override;
  void completeInPrecedenceGroup(
      CodeCompletionCallbacks::PrecedenceGroupCompletionKind SK) override;
  void completeNominalMemberBeginning(
      SmallVectorImpl<StringRef> &Keywords, SourceLoc introducerLoc) override;
  void completeAccessorBeginning(CodeCompletionExpr *E) override;

  void completePoundAvailablePlatform() override;
  void completeImportDecl(ImportPath::Builder &Path) override;
  void completeFileDefaultDecl() override;
  void completeUnresolvedMember(CodeCompletionExpr *E,
                                SourceLoc DotLoc) override;
  void completeCallArg(CodeCompletionExpr *E) override;

  bool canPerformCompleteLabeledTrailingClosure() const override {
    return true;
  }

  void completeReturnStmt(CodeCompletionExpr *E) override;
  void completeThenStmt(CodeCompletionExpr *E) override;
  void completeYieldStmt(CodeCompletionExpr *E,
                         std::optional<unsigned> yieldIndex) override;
  void completeAfterPoundExpr(CodeCompletionExpr *E,
                              std::optional<StmtKind> ParentKind) override;
  void completeAfterPoundDirective() override;
  void completePlatformCondition() override;
  void completeGenericRequirement() override;
  void completeAfterIfStmtElse() override;
  void completeStmtLabel(StmtKind ParentKind) override;
  void completeForEachPatternBeginning(
      bool hasTry, bool hasAwait, bool hasUnsafe) override;
  void completeTypeAttrBeginning() override;
  void completeTypeAttrInheritanceBeginning() override;
  void completeOptionalBinding() override;

  void readyForTypeChecking(SourceFile *SrcFile) override;
};
} // end anonymous namespace

static void addSelectorModifierKeywords(CodeCompletionResultSink &sink) {
  auto addKeyword = [&](StringRef Name, CodeCompletionKeywordKind Kind) {
    CodeCompletionResultBuilder Builder(sink, CodeCompletionResultKind::Keyword,
                                        SemanticContextKind::None);
    Builder.setKeywordKind(Kind);
    Builder.addTextChunk(Name);
    Builder.addCallParameterColon();
    Builder.addSimpleTypedParameter("@objc property", /*IsVarArg=*/false);
  };

  addKeyword("getter", CodeCompletionKeywordKind::None);
  addKeyword("setter", CodeCompletionKeywordKind::None);
}

void CodeCompletionCallbacksImpl::completeDotExpr(CodeCompletionExpr *E,
                                                  SourceLoc DotLoc) {
  assert(P.Tok.is(tok::code_complete));

  // Don't produce any results in an enum element.
  if (InEnumElementRawValue)
    return;

  Desc.Kind = CompletionKind::DotExpr;
  if (ParseExprSelectorContext != ObjCSelectorContext::None)
    CompleteExprSelectorContext = ParseExprSelectorContext;

  Desc.ParsedExpr = E->getBase();
  Desc.DotLoc = DotLoc;
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
}

void CodeCompletionCallbacksImpl::completeStmtOrExpr(CodeCompletionExpr *E) {
  assert(P.Tok.is(tok::code_complete));
  Desc.Kind = CompletionKind::StmtOrExpr;
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
}

void CodeCompletionCallbacksImpl::completePostfixExprBeginning(CodeCompletionExpr *E) {
  assert(P.Tok.is(tok::code_complete));

  // Don't produce any results in an enum element.
  if (InEnumElementRawValue)
    return;

  Desc.Kind = CompletionKind::PostfixExprBeginning;
  if (ParseExprSelectorContext != ObjCSelectorContext::None) {
    CompleteExprSelectorContext = ParseExprSelectorContext;
    if (CompleteExprSelectorContext == ObjCSelectorContext::MethodSelector) {
      addSelectorModifierKeywords(CompletionContext.getResultSink());
    }
  }

  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
}

void CodeCompletionCallbacksImpl::completeForEachSequenceBeginning(
    CodeCompletionExpr *E) {
  assert(P.Tok.is(tok::code_complete));
  Desc.Kind = CompletionKind::ForEachSequence;
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
}

void CodeCompletionCallbacksImpl::completeForEachInKeyword() {
  assert(P.Tok.is(tok::code_complete));
  Desc.Kind = CompletionKind::ForEachInKw;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completePostfixExpr(CodeCompletionExpr *E,
                                                      bool hasSpace) {
  assert(P.Tok.is(tok::code_complete));

  // Don't produce any results in an enum element.
  if (InEnumElementRawValue)
    return;

  Desc.HasSpace = hasSpace;
  Desc.Kind = CompletionKind::PostfixExpr;
  if (ParseExprSelectorContext != ObjCSelectorContext::None)
    CompleteExprSelectorContext = ParseExprSelectorContext;

  Desc.ParsedExpr = E->getBase();
  Desc.CodeCompleteTokenExpr = E;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeExprKeyPath(KeyPathExpr *KPE,
                                                      SourceLoc DotLoc) {
  Desc.Kind = (!KPE || KPE->isObjC()) ? CompletionKind::KeyPathExprObjC
                                      : CompletionKind::KeyPathExprSwift;
  Desc.ParsedExpr = KPE;
  Desc.DotLoc = DotLoc;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completePoundAvailablePlatform() {
  Desc.Kind = CompletionKind::PoundAvailablePlatform;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeTypePossibleFunctionParamBeginning() {
  Desc.Kind = CompletionKind::TypePossibleFunctionParamBeginning;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeTypeDeclResultBeginning() {
  Desc.Kind = CompletionKind::TypeDeclResultBeginning;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeTypeBeginning() {
  Desc.Kind = CompletionKind::TypeBeginning;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeTypeSimpleOrComposition() {
  Desc.Kind = CompletionKind::TypeSimpleOrComposition;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeTypeSimpleBeginning() {
  Desc.Kind = CompletionKind::TypeSimpleBeginning;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeDeclAttrParam(
    ParameterizedDeclAttributeKind DK, int Index, bool HasLabel) {
  Desc.Kind = CompletionKind::AttributeDeclParen;
  Desc.AttrKind = DK;
  Desc.AttrParamIndex = Index;
  Desc.AttrParamHasLabel = HasLabel;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeEffectsSpecifier(bool hasAsync,
                                                           bool hasThrows) {
  Desc.Kind = CompletionKind::EffectsSpecifier;
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.ParsedKeywords.clear();
  if (hasAsync)
    Desc.ParsedKeywords.emplace_back("async");
  if (hasThrows)
    Desc.ParsedKeywords.emplace_back("throws");
}

void CodeCompletionCallbacksImpl::completeDeclAttrBeginning(
    bool Sil, bool isIndependent) {
  Desc.Kind = CompletionKind::AttributeBegin;
  Desc.IsInSil = Sil;
  Desc.CurDeclContext = P.CurDeclContext;
  AttTargetIsIndependent = isIndependent;
}

void CodeCompletionCallbacksImpl::completeInPrecedenceGroup(
    CodeCompletionCallbacks::PrecedenceGroupCompletionKind SK) {
  assert(P.Tok.is(tok::code_complete));

  Desc.PrecedenceGroupKind = SK;
  Desc.Kind = CompletionKind::PrecedenceGroup;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeTypeSimpleWithDot(TypeRepr *TR) {
  assert(TR);
  Desc.Kind = CompletionKind::TypeSimpleWithDot;
  Desc.ParsedTypeLoc = TypeLoc(TR);
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeTypeSimpleWithoutDot(TypeRepr *TR) {
  assert(TR);
  Desc.Kind = CompletionKind::TypeSimpleWithoutDot;
  Desc.ParsedTypeLoc = TypeLoc(TR);
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeTypeSimpleInverted() {
  Desc.Kind = CompletionKind::TypeSimpleInverted;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeCaseStmtKeyword() {
  Desc.Kind = CompletionKind::CaseStmtKeyword;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeCaseStmtBeginning(CodeCompletionExpr *E) {
  assert(!InEnumElementRawValue);

  Desc.Kind = CompletionKind::CaseStmtBeginning;
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
}

void CodeCompletionCallbacksImpl::completeImportDecl(
    ImportPath::Builder &Path) {
  Desc.Kind = CompletionKind::Import;
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.DotLoc = Path.empty() ? SourceLoc() : Path.back().Loc;
  if (Desc.DotLoc.isInvalid())
    return;
  auto Importer = static_cast<ClangImporter *>(
      Desc.CurDeclContext->getASTContext().getClangModuleLoader());
  std::vector<std::string> SubNames;
  Importer->collectSubModuleNames(Path.get().getModulePath(false), SubNames);
  ASTContext &Ctx = Desc.CurDeclContext->getASTContext();
  Path.push_back(Identifier());
  for (StringRef Sub : SubNames) {
    Path.back().Item = Ctx.getIdentifier(Sub);
    Desc.SubModuleNameVisibilityPairs.push_back(std::make_pair(
        Sub.str(), Ctx.getLoadedModule(Path.get().getModulePath(false))));
  }
  Path.pop_back();
}

void CodeCompletionCallbacksImpl::completeFileDefaultDecl() {
  Desc.Kind = CompletionKind::FileDefault;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeUnresolvedMember(CodeCompletionExpr *E,
    SourceLoc DotLoc) {
  Desc.Kind = CompletionKind::UnresolvedMember;
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
  Desc.DotLoc = DotLoc;
}

void CodeCompletionCallbacksImpl::completeCallArg(CodeCompletionExpr *E) {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
  Desc.Kind = CompletionKind::CallArg;
}

void CodeCompletionCallbacksImpl::completeReturnStmt(CodeCompletionExpr *E) {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
  Desc.Kind = CompletionKind::ReturnStmtExpr;
}

void CodeCompletionCallbacksImpl::completeThenStmt(CodeCompletionExpr *E) {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
  Desc.Kind = CompletionKind::ThenStmtExpr;
}

void CodeCompletionCallbacksImpl::completeYieldStmt(
    CodeCompletionExpr *E, std::optional<unsigned> index) {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
  // TODO: use a different completion kind when completing without an index
  // in a multiple-value context.
  Desc.Kind = CompletionKind::YieldStmtExpr;
}

void CodeCompletionCallbacksImpl::completeAfterPoundExpr(
    CodeCompletionExpr *E, std::optional<StmtKind> ParentKind) {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
  Desc.Kind = CompletionKind::AfterPoundExpr;
  Desc.ParentStmtKind = ParentKind;
}

void CodeCompletionCallbacksImpl::completeAfterPoundDirective() {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.Kind = CompletionKind::AfterPoundDirective;
}

void CodeCompletionCallbacksImpl::completePlatformCondition() {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.Kind = CompletionKind::PlatformConditon;
}

void CodeCompletionCallbacksImpl::completeAfterIfStmtElse() {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.Kind = CompletionKind::AfterIfStmtElse;
}

void CodeCompletionCallbacksImpl::completeGenericRequirement() {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.Kind = CompletionKind::GenericRequirement;
}

void CodeCompletionCallbacksImpl::completeNominalMemberBeginning(
    SmallVectorImpl<StringRef> &Keywords, SourceLoc introducerLoc) {
  assert(!InEnumElementRawValue);
  Desc.IntroducerLoc = introducerLoc;
  Desc.ParsedKeywords.clear();
  Desc.ParsedKeywords.append(Keywords.begin(), Keywords.end());
  Desc.Kind = CompletionKind::NominalMemberBeginning;
  Desc.CurDeclContext = P.CurDeclContext;
}

void CodeCompletionCallbacksImpl::completeAccessorBeginning(
    CodeCompletionExpr *E) {
  Desc.Kind = CompletionKind::AccessorBeginning;
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.CodeCompleteTokenExpr = E;
}

void CodeCompletionCallbacksImpl::completeStmtLabel(StmtKind ParentKind) {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.Kind = CompletionKind::StmtLabel;
  Desc.ParentStmtKind = ParentKind;
}

void CodeCompletionCallbacksImpl::completeForEachPatternBeginning(
    bool hasTry, bool hasAwait, bool hasUnsafe) {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.Kind = CompletionKind::ForEachPatternBeginning;
  Desc.ParsedKeywords.clear();
  if (hasTry)
    Desc.ParsedKeywords.emplace_back("try");
  if (hasAwait)
    Desc.ParsedKeywords.emplace_back("await");
  if (hasUnsafe)
    Desc.ParsedKeywords.emplace_back("unsafe");
}

void CodeCompletionCallbacksImpl::completeOptionalBinding() {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.Kind = CompletionKind::OptionalBinding;
}

void CodeCompletionCallbacksImpl::completeTypeAttrBeginning() {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.Kind = CompletionKind::TypeAttrBeginning;
}

void CodeCompletionCallbacksImpl::completeTypeAttrInheritanceBeginning() {
  Desc.CurDeclContext = P.CurDeclContext;
  Desc.Kind = CompletionKind::TypeAttrInheritanceBeginning;
}

bool swift::ide::isDynamicLookup(Type T) {
  return T->getRValueType()->isAnyObject();
}

static bool isClangSubModule(ModuleDecl *TheModule) {
  if (auto ClangMod = TheModule->findUnderlyingClangModule())
    return ClangMod->isSubModule();
  return false;
}

static void addKeyword(CodeCompletionResultSink &Sink, StringRef Name,
                       CodeCompletionKeywordKind Kind,
                       StringRef TypeAnnotation = "",
                       CodeCompletionFlair Flair = {}) {
  CodeCompletionResultBuilder Builder(Sink, CodeCompletionResultKind::Keyword,
                                      SemanticContextKind::None);
  Builder.setKeywordKind(Kind);
  Builder.addKeyword(Name);
  Builder.addFlair(Flair);
  if (!TypeAnnotation.empty())
    Builder.addTypeAnnotation(TypeAnnotation);
  Builder.setResultTypeNotApplicable();
}

static void addDeclKeywords(CodeCompletionResultSink &Sink, DeclContext *DC,
                            const LangOptions &langOpts) {
  auto isTypeDeclIntroducer = [](CodeCompletionKeywordKind Kind,
                                 std::optional<DeclAttrKind> DAK) -> bool {
    switch (Kind) {
    case CodeCompletionKeywordKind::kw_protocol:
    case CodeCompletionKeywordKind::kw_class:
    case CodeCompletionKeywordKind::kw_struct:
    case CodeCompletionKeywordKind::kw_enum:
    case CodeCompletionKeywordKind::kw_extension:
      return true;
    default:
      break;
    }
    return false;
  };
  auto isTopLevelOnlyDeclIntroducer =
      [](CodeCompletionKeywordKind Kind,
         std::optional<DeclAttrKind> DAK) -> bool {
    switch (Kind) {
    case CodeCompletionKeywordKind::kw_operator:
    case CodeCompletionKeywordKind::kw_precedencegroup:
    case CodeCompletionKeywordKind::kw_import:
    case CodeCompletionKeywordKind::kw_protocol:
    case CodeCompletionKeywordKind::kw_extension:
      return true;
    default:
      return false;
    }
  };

  auto getFlair = [&](CodeCompletionKeywordKind Kind,
                      std::optional<DeclAttrKind> DAK) -> CodeCompletionFlair {
    if (isCodeCompletionAtTopLevelOfLibraryFile(DC)) {
      // Type decls are common in library file top-level.
      if (isTypeDeclIntroducer(Kind, DAK))
        return CodeCompletionFlairBit::CommonKeywordAtCurrentPosition;
    }
    if (isa<ProtocolDecl>(DC)) {
      // Protocols cannot have nested type decls (other than 'typealias').
      if (isTypeDeclIntroducer(Kind, DAK))
        return CodeCompletionFlairBit::RareKeywordAtCurrentPosition;
    }
    if (DC->isTypeContext()) {
      // Top-level only decls are invalid in type context.
      if (isTopLevelOnlyDeclIntroducer(Kind, DAK))
        return CodeCompletionFlairBit::RareKeywordAtCurrentPosition;
    }
    if (isCompletionDeclContextLocalContext(DC)) {
      // Local type decl are valid, but not common.
      if (isTypeDeclIntroducer(Kind, DAK))
        return CodeCompletionFlairBit::RareKeywordAtCurrentPosition;

      // Top-level only decls are invalid in function body.
      if (isTopLevelOnlyDeclIntroducer(Kind, DAK))
        return CodeCompletionFlairBit::RareKeywordAtCurrentPosition;

      // 'init', 'deinit' and 'subscript' are invalid in function body.
      // Access control modifiers are invalid in function body.
      switch (Kind) {
      case CodeCompletionKeywordKind::kw_init:
      case CodeCompletionKeywordKind::kw_deinit:
      case CodeCompletionKeywordKind::kw_subscript:
      case CodeCompletionKeywordKind::kw_private:
      case CodeCompletionKeywordKind::kw_fileprivate:
      case CodeCompletionKeywordKind::kw_internal:
      case CodeCompletionKeywordKind::kw_public:
      case CodeCompletionKeywordKind::kw_static:
        return CodeCompletionFlairBit::RareKeywordAtCurrentPosition;

      default:
        break;
      }

      // These modifiers are invalid for decls in function body.
      if (DAK) {
        switch (*DAK) {
        case DeclAttrKind::Lazy:
        case DeclAttrKind::Final:
        case DeclAttrKind::Infix:
        case DeclAttrKind::Frozen:
        case DeclAttrKind::Prefix:
        case DeclAttrKind::Postfix:
        case DeclAttrKind::Dynamic:
        case DeclAttrKind::Override:
        case DeclAttrKind::Optional:
        case DeclAttrKind::Required:
        case DeclAttrKind::Convenience:
        case DeclAttrKind::AccessControl:
        case DeclAttrKind::Nonisolated:
          return CodeCompletionFlairBit::RareKeywordAtCurrentPosition;

        default:
          break;
        }
      }
    }
    return std::nullopt;
  };

  auto AddDeclKeyword = [&](StringRef Name, CodeCompletionKeywordKind Kind,
                            std::optional<DeclAttrKind> DAK) {
    if (Name == "let" || Name == "var") {
      // Treat keywords that could be the start of a pattern specially.
      return;
    }

    // FIXME: This should use canUseAttributeOnDecl.

    // Remove user inaccessible keywords.
    if (DAK.has_value() && DeclAttribute::isUserInaccessible(*DAK))
      return;

    // Remove keywords only available when concurrency is enabled.
    if (DAK.has_value() && !langOpts.EnableExperimentalConcurrency &&
        DeclAttribute::isConcurrencyOnly(*DAK))
      return;

    // Remove experimental keywords.
    if (DAK.has_value())
      if (auto feature = DeclAttribute::getRequiredFeature(*DAK))
        if (!langOpts.hasFeature(*feature))
          return;

    CodeCompletionFlair flair = getFlair(Kind, DAK);

    // Special case for 'actor'. Get the same flair with 'kw_class'.
    if (Kind == CodeCompletionKeywordKind::None && Name == "actor")
      flair = getFlair(CodeCompletionKeywordKind::kw_class, std::nullopt);

    addKeyword(Sink, Name, Kind, /*TypeAnnotation=*/"", flair);
  };

#define DECL_KEYWORD(kw)                                                       \
  AddDeclKeyword(#kw, CodeCompletionKeywordKind::kw_##kw, std::nullopt);
#include "swift/AST/TokenKinds.def"
  // Manually add "actor" because it's a contextual keyword.
  AddDeclKeyword("actor", CodeCompletionKeywordKind::None, std::nullopt);

  // Context-sensitive keywords.
  auto AddCSKeyword = [&](StringRef Name, DeclAttrKind Kind) {
    AddDeclKeyword(Name, CodeCompletionKeywordKind::None, Kind);
  };

#define CONTEXTUAL_CASE(KW, CLASS) AddCSKeyword(#KW, DeclAttrKind::CLASS);
#define CONTEXTUAL_DECL_ATTR(KW, CLASS, ...) CONTEXTUAL_CASE(KW, CLASS)
#define CONTEXTUAL_DECL_ATTR_ALIAS(KW, CLASS) CONTEXTUAL_CASE(KW, CLASS)
#define CONTEXTUAL_SIMPLE_DECL_ATTR(KW, CLASS, ...) CONTEXTUAL_CASE(KW, CLASS)
#include <swift/AST/DeclAttr.def>
#undef CONTEXTUAL_CASE
}

static void addStmtKeywords(CodeCompletionResultSink &Sink, DeclContext *DC,
                            bool MaybeFuncBody) {
  CodeCompletionFlair flair;
  // Starting a statement at top-level in non-script files is invalid.
  if (isCodeCompletionAtTopLevelOfLibraryFile(DC)) {
    flair |= CodeCompletionFlairBit::ExpressionAtNonScriptOrMainFileScope;
  }

  auto AddStmtKeyword = [&](StringRef Name, CodeCompletionKeywordKind Kind) {
    if (!MaybeFuncBody && Kind == CodeCompletionKeywordKind::kw_return)
      return;

    // 'in' keyword is added in 'addClosureSignatureKeywordsIfApplicable' if
    // needed.
    if (Kind == CodeCompletionKeywordKind::kw_in)
      return;

    addKeyword(Sink, Name, Kind, "", flair);
  };
#define STMT_KEYWORD(kw) AddStmtKeyword(#kw, CodeCompletionKeywordKind::kw_##kw);
#include "swift/AST/TokenKinds.def"
}

static void addCaseStmtKeywords(CodeCompletionResultSink &Sink) {
  addKeyword(Sink, "case", CodeCompletionKeywordKind::kw_case);
  addKeyword(Sink, "default", CodeCompletionKeywordKind::kw_default);
}

static void addLetVarKeywords(CodeCompletionResultSink &Sink) {
  addKeyword(Sink, "let", CodeCompletionKeywordKind::kw_let);
  addKeyword(Sink, "var", CodeCompletionKeywordKind::kw_var);
}

static void addAccessorKeywords(CodeCompletionResultSink &Sink) {
  addKeyword(Sink, "get", CodeCompletionKeywordKind::None);
  addKeyword(Sink, "set", CodeCompletionKeywordKind::None);
  addKeyword(Sink, "init", CodeCompletionKeywordKind::None);
}

static void addObserverKeywords(CodeCompletionResultSink &Sink) {
  addKeyword(Sink, "willSet", CodeCompletionKeywordKind::None);
  addKeyword(Sink, "didSet", CodeCompletionKeywordKind::None);
}

static void addKeywordsAfterReturn(CodeCompletionResultSink &Sink, DeclContext *DC) {
  // `return nil` is not actually represented as a `ReturnExpr` in the AST but
  // gets translated to a `FailStmt`. We thus can't produce the 'nil' completion
  // using the solver-based implementation. Add the result manually.
  if (auto ctor = dyn_cast_or_null<ConstructorDecl>(DC->getAsDecl())) {
    if (ctor->isFailable()) {
      Type resultType = ctor->getResultInterfaceType();

      // Note that `TypeContext` must stay alive for the duration of
      // `~CodeCodeCompletionResultBuilder()`.
      ExpectedTypeContext TypeContext;
      TypeContext.setPossibleTypes({DC->mapTypeIntoEnvironment(resultType)});

      CodeCompletionResultBuilder Builder(Sink, CodeCompletionResultKind::Literal,
                                          SemanticContextKind::None);
      Builder.setLiteralKind(CodeCompletionLiteralKind::NilLiteral);
      Builder.addKeyword("nil");
      Builder.addTypeAnnotation(resultType, PrintOptions());
      Builder.setResultTypes(resultType);
      Builder.setTypeContext(TypeContext, DC);
    }
  }
}

void swift::ide::addExprKeywords(CodeCompletionResultSink &Sink,
                                 DeclContext *DC) {
  // Expression is invalid at top-level of non-script files.
  CodeCompletionFlair flair;
  if (isCodeCompletionAtTopLevelOfLibraryFile(DC)) {
    flair |= CodeCompletionFlairBit::ExpressionAtNonScriptOrMainFileScope;
  }

  // Expr keywords.
  addKeyword(Sink, "try", CodeCompletionKeywordKind::kw_try, "", flair);
  addKeyword(Sink, "try!", CodeCompletionKeywordKind::kw_try, "", flair);
  addKeyword(Sink, "try?", CodeCompletionKeywordKind::kw_try, "", flair);
  addKeyword(Sink, "await", CodeCompletionKeywordKind::None, "", flair);
  addKeyword(Sink, "consume", CodeCompletionKeywordKind::None, "", flair);
  addKeyword(Sink, "copy", CodeCompletionKeywordKind::None, "", flair);
}

void swift::ide::addSuperKeyword(CodeCompletionResultSink &Sink,
                                 DeclContext *DC) {
  if (!DC)
    return;
  auto *TC = DC->getInnermostTypeContext();
  if (!TC)
    return;
  auto *CD = TC->getSelfClassDecl();
  if (!CD)
    return;
  Type ST = CD->getSuperclass();
  if (ST.isNull() || ST->is<ErrorType>())
    return;

  CodeCompletionResultBuilder Builder(Sink, CodeCompletionResultKind::Keyword,
                                      SemanticContextKind::CurrentNominal);
  if (auto *AFD = dyn_cast<AbstractFunctionDecl>(DC)) {
    if (AFD->getOverriddenDecl() != nullptr) {
      Builder.addFlair(CodeCompletionFlairBit::CommonKeywordAtCurrentPosition);
    }
  }

  Builder.setKeywordKind(CodeCompletionKeywordKind::kw_super);
  Builder.addKeyword("super");
  Builder.addTypeAnnotation(ST, PrintOptions());
}

static void addAnyTypeKeyword(CodeCompletionResultSink &Sink, Type T) {
  CodeCompletionResultBuilder Builder(Sink, CodeCompletionResultKind::Keyword,
                                      SemanticContextKind::None);
  Builder.setKeywordKind(CodeCompletionKeywordKind::None);
  Builder.addKeyword("Any");
  Builder.addTypeAnnotation(T, PrintOptions());
}

static void
addClosureSignatureKeywordsIfApplicable(CodeCompletionResultSink &Sink,
                                        DeclContext *DC) {
  ClosureExpr *closure = dyn_cast<ClosureExpr>(DC);
  if (!closure)
    return;
  if (closure->getInLoc().isValid())
    return;

  addKeyword(Sink, "in", CodeCompletionKeywordKind::kw_in,
             /*TypeAnnotation=*/"",
             CodeCompletionFlairBit::CommonKeywordAtCurrentPosition);
}

void CodeCompletionPerformer::addKeywords(CodeCompletionResultSink &Sink,
                                          bool MaybeFuncBody) {
  auto addEffectsSpecifierKeywords = [&] {
    if (!llvm::is_contained(Desc.ParsedKeywords, "async"))
      addKeyword(Sink, "async", CodeCompletionKeywordKind::None);
    if (!llvm::is_contained(Desc.ParsedKeywords, "throws"))
      addKeyword(Sink, "throws", CodeCompletionKeywordKind::kw_throws);
  };

  switch (Desc.Kind) {
  case CompletionKind::None:
  case CompletionKind::DotExpr:
  case CompletionKind::AttributeDeclParen:
  case CompletionKind::AttributeBegin:
  case CompletionKind::PoundAvailablePlatform:
  case CompletionKind::Import:
  case CompletionKind::FileDefault:
  case CompletionKind::UnresolvedMember:
  case CompletionKind::AfterPoundExpr:
  case CompletionKind::AfterPoundDirective:
  case CompletionKind::PlatformConditon:
  case CompletionKind::GenericRequirement:
  case CompletionKind::KeyPathExprObjC:
  case CompletionKind::KeyPathExprSwift:
  case CompletionKind::PrecedenceGroup:
  case CompletionKind::StmtLabel:
  case CompletionKind::TypeAttrBeginning:
  case CompletionKind::TypeAttrInheritanceBeginning:
  case CompletionKind::OptionalBinding:
    break;

  case CompletionKind::EffectsSpecifier:
    addEffectsSpecifierKeywords();
    break;

  case CompletionKind::AccessorBeginning: {
    // TODO: Omit already declared or mutally exclusive accessors.
    //       E.g. If 'get' is already declared, emit 'set' only.
    addAccessorKeywords(Sink);

    // Only 'var' for non-protocol context can have 'willSet' and 'didSet'.
    assert(Desc.ParsedDecl);
    VarDecl *var = dyn_cast<VarDecl>(Desc.ParsedDecl);
    if (auto accessor = dyn_cast<AccessorDecl>(Desc.ParsedDecl))
      var = dyn_cast<VarDecl>(accessor->getStorage());
    if (var && !var->getDeclContext()->getSelfProtocolDecl())
      addObserverKeywords(Sink);

    if (!isa<AccessorDecl>(Desc.ParsedDecl))
      break;

    MaybeFuncBody = true;
    LLVM_FALLTHROUGH;
  }
  case CompletionKind::StmtOrExpr:
    addDeclKeywords(Sink, Desc.CurDeclContext, Context.LangOpts);
    addStmtKeywords(Sink, Desc.CurDeclContext, MaybeFuncBody);
    addClosureSignatureKeywordsIfApplicable(Sink, Desc.CurDeclContext);

    LLVM_FALLTHROUGH;
  case CompletionKind::PostfixExprBeginning:
    // We need to add 'let' and 'var' keywords in expression position here as
    // we initially parse patterns as expressions.
    // FIXME: We ought to be able to determine if we're in a pattern context and
    // only enable 'let' and 'var' in that case.
    addLetVarKeywords(Sink);

    LLVM_FALLTHROUGH;
  case CompletionKind::ReturnStmtExpr:
    addKeywordsAfterReturn(Sink, Desc.CurDeclContext);
    LLVM_FALLTHROUGH;
  case CompletionKind::ThenStmtExpr:
  case CompletionKind::YieldStmtExpr:
  case CompletionKind::ForEachSequence:
    addSuperKeyword(Sink, Desc.CurDeclContext);
    addExprKeywords(Sink, Desc.CurDeclContext);
    addAnyTypeKeyword(Sink, Desc.CurDeclContext->getASTContext().TheAnyType);
    if (Desc.Kind == CompletionKind::ForEachSequence)
      addKeyword(Sink, "repeat", CodeCompletionKeywordKind::kw_repeat);
    break;

  case CompletionKind::CallArg:
    // Note that we don't add keywords here as the completion might be for
    // an argument label. ArgumentTypeCheckCompletionCallback::collectResults
    // adds the keywords after type checking when the completion is not for an
    // argument label.
    break;

  case CompletionKind::CaseStmtKeyword:
    addCaseStmtKeywords(Sink);
    break;

  case CompletionKind::PostfixExpr:
    // Suggest 'in' for '{ value <HERE>'.
    if (Desc.HasSpace)
      addClosureSignatureKeywordsIfApplicable(Sink, Desc.CurDeclContext);

    break;
  case CompletionKind::CaseStmtBeginning:
  case CompletionKind::TypeSimpleWithDot:
  case CompletionKind::TypeSimpleInverted:
    break;

  case CompletionKind::TypeSimpleWithoutDot:
    // Suggest effects specifiers after a tuple type because it may be
    // intended as a parameter list.
    if (isa_and_nonnull<TupleTypeRepr>(Desc.ParsedTypeLoc.getTypeRepr())) {
      addEffectsSpecifierKeywords();
    }
    break;

  case CompletionKind::TypePossibleFunctionParamBeginning:
    addKeyword(Sink, "inout", CodeCompletionKeywordKind::kw_inout);
    addKeyword(Sink, "borrowing", CodeCompletionKeywordKind::None);
    addKeyword(Sink, "consuming", CodeCompletionKeywordKind::None);
    addKeyword(Sink, "isolated", CodeCompletionKeywordKind::None);
    LLVM_FALLTHROUGH;
  case CompletionKind::TypeDeclResultBeginning:
    addKeyword(Sink, "sending", CodeCompletionKeywordKind::None);
    LLVM_FALLTHROUGH;
  case CompletionKind::TypeBeginning:
    // Not technically allowed after '->', since you need to write in parens.
    if (Desc.Kind != CompletionKind::TypeDeclResultBeginning)
      addKeyword(Sink, "repeat", CodeCompletionKeywordKind::None);
    LLVM_FALLTHROUGH;
  case CompletionKind::TypeSimpleOrComposition:
    addKeyword(Sink, "some", CodeCompletionKeywordKind::None);
    addKeyword(Sink, "any", CodeCompletionKeywordKind::None);
    addKeyword(Sink, "each", CodeCompletionKeywordKind::None);
    LLVM_FALLTHROUGH;
  case CompletionKind::TypeSimpleBeginning:
    addAnyTypeKeyword(Sink, Desc.CurDeclContext->getASTContext().TheAnyType);
    break;

  case CompletionKind::NominalMemberBeginning: {
    bool HasDeclIntroducer =
        llvm::find_if(Desc.ParsedKeywords, [this](const StringRef kw) {
          return llvm::StringSwitch<bool>(kw)
              .Case("associatedtype", true)
              .Case("class", !Desc.CurDeclContext ||
                                 !isa<ClassDecl>(Desc.CurDeclContext))
              .Case("deinit", true)
              .Case("enum", true)
              .Case("extension", true)
              .Case("func", true)
              .Case("import", true)
              .Case("init", true)
              .Case("let", true)
              .Case("operator", true)
              .Case("precedencegroup", true)
              .Case("protocol", true)
              .Case("struct", true)
              .Case("subscript", true)
              .Case("typealias", true)
              .Case("var", true)
              .Default(false);
        }) != Desc.ParsedKeywords.end();
    if (!HasDeclIntroducer) {
      addDeclKeywords(Sink, Desc.CurDeclContext, Context.LangOpts);
      addLetVarKeywords(Sink);
    }
    break;
  }

  case CompletionKind::AfterIfStmtElse:
    addKeyword(Sink, "if", CodeCompletionKeywordKind::kw_if);
    break;
  case CompletionKind::ForEachPatternBeginning:
    if (!llvm::is_contained(Desc.ParsedKeywords, "try"))
      addKeyword(Sink, "try", CodeCompletionKeywordKind::kw_try);
    if (!llvm::is_contained(Desc.ParsedKeywords, "await"))
      addKeyword(Sink, "await", CodeCompletionKeywordKind::None);
    addKeyword(Sink, "var", CodeCompletionKeywordKind::kw_var);
    addKeyword(Sink, "case", CodeCompletionKeywordKind::kw_case);
    break;
  case CompletionKind::ForEachInKw:
    addKeyword(Sink, "in", CodeCompletionKeywordKind::kw_in);
  }
}

static void addPoundDirectives(CodeCompletionResultSink &Sink) {
  auto addWithName =
      [&](StringRef name, CodeCompletionKeywordKind K,
          llvm::function_ref<void(CodeCompletionResultBuilder &)> consumer =
              nullptr) {
        CodeCompletionResultBuilder Builder(Sink,
                                            CodeCompletionResultKind::Keyword,
                                            SemanticContextKind::None);
        Builder.addBaseName(name);
        Builder.setKeywordKind(K);
        if (consumer)
          consumer(Builder);
      };

  addWithName("sourceLocation", CodeCompletionKeywordKind::pound_sourceLocation,
              [&] (CodeCompletionResultBuilder &Builder) {
    Builder.addLeftParen();
    Builder.addTextChunk("file");
    Builder.addCallParameterColon();
    Builder.addSimpleTypedParameter("String");
    Builder.addComma();
    Builder.addTextChunk("line");
    Builder.addCallParameterColon();
    Builder.addSimpleTypedParameter("Int");
    Builder.addRightParen();
  });

#ifndef SWIFT_BUILD_SWIFT_SYNTAX
  addWithName("warning", CodeCompletionKeywordKind::pound_warning,
              [&] (CodeCompletionResultBuilder &Builder) {
    Builder.addLeftParen();
    Builder.addTextChunk("\"");
    Builder.addSimpleNamedParameter("message");
    Builder.addTextChunk("\"");
    Builder.addRightParen();
  });
  addWithName("error", CodeCompletionKeywordKind::pound_error,
              [&] (CodeCompletionResultBuilder &Builder) {
    Builder.addLeftParen();
    Builder.addTextChunk("\"");
    Builder.addSimpleNamedParameter("message");
    Builder.addTextChunk("\"");
    Builder.addRightParen();
  });
#endif

  addWithName("if ", CodeCompletionKeywordKind::pound_if,
              [&] (CodeCompletionResultBuilder &Builder) {
    Builder.addSimpleNamedParameter("condition");
  });

  // FIXME: These directives are only valid in conditional completion block.
  addWithName("elseif ", CodeCompletionKeywordKind::pound_elseif,
              [&] (CodeCompletionResultBuilder &Builder) {
    Builder.addSimpleNamedParameter("condition");
  });
  addWithName("else", CodeCompletionKeywordKind::pound_else);
  addWithName("endif", CodeCompletionKeywordKind::pound_endif);
}

/// Add platform conditions used in '#if' and '#elseif' directives.
static void addPlatformConditions(CodeCompletionResultSink &Sink) {
  auto addWithName =
      [&](StringRef Name,
          llvm::function_ref<void(CodeCompletionResultBuilder & Builder)>
              consumer) {
        CodeCompletionResultBuilder Builder(
            Sink, CodeCompletionResultKind::Pattern,
            // FIXME: SemanticContextKind::CurrentModule is not correct.
            // Use 'None' (and fix prioritization) or introduce a new context.
            SemanticContextKind::CurrentModule);
        Builder.addFlair(CodeCompletionFlairBit::ExpressionSpecific);
        Builder.addBaseName(Name);
        Builder.addLeftParen();
        consumer(Builder);
        Builder.addRightParen();
      };

  addWithName("os", [](CodeCompletionResultBuilder &Builder) {
    Builder.addSimpleNamedParameter("name");
  });
  addWithName("arch", [](CodeCompletionResultBuilder &Builder) {
    Builder.addSimpleNamedParameter("name");
  });
  addWithName("canImport", [](CodeCompletionResultBuilder &Builder) {
    Builder.addSimpleNamedParameter("module");
  });
  addWithName("targetEnvironment", [](CodeCompletionResultBuilder &Builder) {
    Builder.addTextChunk("simulator");
  });
  addWithName("targetEnvironment", [](CodeCompletionResultBuilder &Builder) {
    Builder.addTextChunk("macCatalyst");
  });
  addWithName("swift", [](CodeCompletionResultBuilder &Builder) {
    Builder.addTextChunk(">=");
    Builder.addSimpleNamedParameter("version");
  });
  addWithName("swift", [](CodeCompletionResultBuilder &Builder) {
    Builder.addTextChunk("<");
    Builder.addSimpleNamedParameter("version");
  });
  addWithName("compiler", [](CodeCompletionResultBuilder &Builder) {
    Builder.addTextChunk(">=");
    Builder.addSimpleNamedParameter("version");
  });
  addWithName("compiler", [](CodeCompletionResultBuilder &Builder) {
    Builder.addTextChunk("<");
    Builder.addSimpleNamedParameter("version");
  });

  addKeyword(Sink, "true", CodeCompletionKeywordKind::kw_true, "Bool");
  addKeyword(Sink, "false", CodeCompletionKeywordKind::kw_false, "Bool");
}

/// Add flags specified by '-D' to completion results.
static void addConditionalCompilationFlags(ASTContext &Ctx,
                                           CodeCompletionResultSink &Sink) {
  for (auto Flag : Ctx.LangOpts.getCustomConditionalCompilationFlags()) {
    // TODO: Should we filter out some flags?
    CodeCompletionResultBuilder Builder(
        Sink, CodeCompletionResultKind::Keyword,
        // FIXME: SemanticContextKind::CurrentModule is not correct.
        // Use 'None' (and fix prioritization) or introduce a new context.
        SemanticContextKind::CurrentModule);
    Builder.addFlair(CodeCompletionFlairBit::ExpressionSpecific);
    Builder.addTextChunk(Flag);
  }
}

/// Add flairs to the each item in \p results .
///
/// If \p Sink is passed, the pointer of the each result may be replaced with a
/// pointer to the new item allocated in \p Sink.
/// If \p Sink is nullptr, the pointee of each result may be modified in place.
void swift::ide::postProcessCompletionResults(
    MutableArrayRef<CodeCompletionResult *> results, CompletionKind Kind,
    const DeclContext *DC, CodeCompletionResultSink *Sink) {
  for (CodeCompletionResult *&result : results) {
    bool modified = false;
    auto flair = result->getFlair();

    // Starting a statement with a protocol name is not common. So protocol
    // names at non-type name position are "rare".
    if (result->getKind() == CodeCompletionResultKind::Declaration &&
        result->getAssociatedDeclKind() == CodeCompletionDeclKind::Protocol &&
        Kind != CompletionKind::TypePossibleFunctionParamBeginning &&
        Kind != CompletionKind::TypeBeginning &&
        Kind != CompletionKind::TypeSimpleOrComposition &&
        Kind != CompletionKind::TypeSimpleBeginning &&
        Kind != CompletionKind::TypeSimpleWithoutDot &&
        Kind != CompletionKind::TypeSimpleWithDot &&
        Kind != CompletionKind::TypeSimpleInverted &&
        Kind != CompletionKind::TypeDeclResultBeginning &&
        Kind != CompletionKind::GenericRequirement) {
      flair |= CodeCompletionFlairBit::RareTypeAtCurrentPosition;
      modified = true;
    }

    // Starting a statement at top-level in non-script files is invalid.
    if (Kind == CompletionKind::StmtOrExpr &&
        result->getKind() == CodeCompletionResultKind::Declaration &&
        isCodeCompletionAtTopLevelOfLibraryFile(DC)) {
      flair |= CodeCompletionFlairBit::ExpressionAtNonScriptOrMainFileScope;
      modified = true;
    }

    if (!modified)
      continue;

    if (Sink) {
      // Replace the result with a new result with the flair.
      result = result->withFlair(flair, *Sink);
    } else {
      // 'Sink' == nullptr means the result is modifiable in place.
      result->setFlair(flair);
    }
  }
}

void swift::ide::collectCompletionResults(
    CodeCompletionContext &CompletionContext, CompletionLookup &Lookup,
    DeclContext *DC, const ExpectedTypeContext &TypeContext,
    bool CanCurrDeclContextHandleAsync) {
  auto &SF = *DC->getParentSourceFile();
  llvm::SmallPtrSet<Identifier, 8> seenModuleNames;
  std::vector<RequestedCachedModule> RequestedModules;

  SmallPtrSet<ModuleDecl *, 4> explictlyImportedModules;
  {
    // Collect modules directly imported in this SourceFile.
    SmallVector<ImportedModule, 4> directImport;
    SF.getImportedModules(directImport, ModuleDecl::getImportFilterLocal());
    for (auto import : directImport)
      explictlyImportedModules.insert(import.importedModule);

    // Exclude modules implicitly imported in the current module.
    auto implicitImports = SF.getParentModule()->getImplicitImports();
    for (auto import : implicitImports.imports)
      explictlyImportedModules.erase(import.module.importedModule);

    // Consider the current module "explicit".
    explictlyImportedModules.insert(SF.getParentModule());
  }

  for (auto &Request: Lookup.RequestedCachedResults) {
    llvm::DenseSet<CodeCompletionCache::Key> ImportsSeen;
    auto handleImport = [&](ImportedModule Import) {
      ModuleDecl *TheModule = Import.importedModule;
      ImportPath::Access Path = Import.accessPath;
      if (TheModule->getFiles().empty())
        return;

      // Clang submodules are ignored and there's no lookup cost involved,
      // so just ignore them and don't put the empty results in the cache
      // because putting a lot of objects in the cache will push out
      // other lookups.
      if (isClangSubModule(TheModule))
        return;

      std::vector<std::string> AccessPath;
      for (auto Piece : Path) {
        AccessPath.push_back(std::string(Piece.Item));
      }

      StringRef ModuleFilename = TheModule->getModuleFilename();
      // ModuleFilename can be empty if something strange happened during
      // module loading, for example, the module file is corrupted.
      if (!ModuleFilename.empty()) {
        llvm::SmallVector<std::string, 2> spiGroups;
        for (auto Import : SF.getImports()) {
          if (Import.module.importedModule == TheModule) {
            for (auto SpiGroup : Import.spiGroups) {
              spiGroups.push_back(SpiGroup.str().str());
            }
            break;
          }
        }
        llvm::sort(spiGroups);
        CodeCompletionCache::Key K{
            ModuleFilename.str(),
            std::string(TheModule->getName()),
            AccessPath,
            Request.NeedLeadingDot,
            SF.hasTestableOrPrivateImport(
                AccessLevel::Internal, TheModule,
                SourceFile::ImportQueryKind::TestableOnly),
            SF.hasTestableOrPrivateImport(
                AccessLevel::Internal, TheModule,
                SourceFile::ImportQueryKind::PrivateOnly),
            spiGroups,
            CompletionContext.getAddInitsToTopLevel(),
            CompletionContext.addCallWithNoDefaultArgs(),
            CompletionContext.getAnnotateResult()};

        using PairType = llvm::DenseSet<swift::ide::CodeCompletionCache::Key,
            llvm::DenseMapInfo<CodeCompletionCache::Key>>::iterator;
        std::pair<PairType, bool> Result = ImportsSeen.insert(K);
        if (!Result.second)
          return; // already handled.
        RequestedModules.push_back({std::move(K), TheModule, Request.Filter});

        auto TheModuleName = TheModule->getName();
        if (Request.Filter.contains(CodeCompletionFilterFlag::Module) &&
            (!Lookup.isHiddenModuleName(TheModuleName) ||
             explictlyImportedModules.contains(TheModule)) &&
            seenModuleNames.insert(TheModuleName).second)
          Lookup.addModuleName(TheModule);
      }
    };

    if (Request.TheModule) {
      // FIXME: actually check imports.
      for (auto Import : namelookup::getAllImports(Request.TheModule)) {
        handleImport(Import);
      }
    } else {
      // Add results from current module.
      Lookup.getToplevelCompletions(Request.Filter);

      // Add the qualifying module name
      auto curModule = SF.getParentModule();
      if (Request.Filter.contains(CodeCompletionFilterFlag::Module) &&
          seenModuleNames.insert(curModule->getName()).second)
        Lookup.addModuleName(curModule);

      // Add results for all imported modules.
      SmallVector<ImportedModule, 4> Imports;
      SF.getImportedModules(Imports, ModuleDecl::getImportFilterLocal());

      for (auto Imported : Imports) {
        for (auto Import : namelookup::getAllImports(Imported.importedModule))
          handleImport(Import);
      }
    }
  }
  Lookup.RequestedCachedResults.clear();
  CompletionContext.typeContextKind = Lookup.typeContextKind();

  postProcessCompletionResults(CompletionContext.getResultSink().Results,
                               CompletionContext.CodeCompletionKind, DC,
                               /*Sink=*/nullptr);

  CompletionContext.addResultsFromModules(RequestedModules, TypeContext, DC,
                                          CanCurrDeclContextHandleAsync);
}

bool CodeCompletionPerformer::typecheckParsedType() {
  assert(Desc.ParsedTypeLoc.getTypeRepr() && "should have a TypeRepr");
  if (Desc.ParsedTypeLoc.wasValidated() && !Desc.ParsedTypeLoc.isError()) {
    return true;
  }

  const auto ty = swift::performTypeResolution(
      Desc.ParsedTypeLoc.getTypeRepr(), Context,
      Desc.CurDeclContext->getGenericSignatureOfContext(),
      /*SILContext=*/nullptr, Desc.CurDeclContext,
      /*ProduceDiagnostics=*/false);
  if (!ty->hasError()) {
    Desc.ParsedTypeLoc.setType(Desc.CurDeclContext->mapTypeIntoEnvironment(ty));
    return true;
  }

  Desc.ParsedTypeLoc.setType(ty);

  // It doesn't type check as a type, so see if it's a qualifying module name.
  if (auto *declRefTR =
          dyn_cast<DeclRefTypeRepr>(Desc.ParsedTypeLoc.getTypeRepr())) {
    // If it has more than one component, it can't be a module name.
    if (isa<QualifiedIdentTypeRepr>(declRefTR))
      return false;

    ImportPath::Module::Builder builder(
        declRefTR->getNameRef().getBaseIdentifier(), declRefTR->getLoc());

    if (auto Module = Context.getLoadedModule(builder.get()))
      Desc.ParsedTypeLoc.setType(ModuleType::get(Module));
    return true;
  }
  return false;
}

void CodeCompletionPerformer::typeCheckWithLookup(
    TypeCheckCompletionCallback &Lookup, SourceLoc CompletionLoc) {
  llvm::SaveAndRestore<TypeCheckCompletionCallback *> CompletionCollector(
      Context.CompletionCallback, &Lookup);
  if (Desc.AttrWithCompletion) {
    /// The attribute might not be attached to the AST if there is no var
    /// decl it could be attached to. Type check it standalone.

    auto &ctx = Desc.CurDeclContext->getASTContext();

    // First try to check it as an attached macro.
    (void)Desc.AttrWithCompletion->getResolvedMacro();

    // If that fails, type check as a call to the attribute's type. This is
    // how, e.g., property wrappers are modelled.
    if (!Lookup.gotCallback()) {
      ASTNode Call = CallExpr::create(
          ctx, Desc.AttrWithCompletion->getTypeExpr(),
          Desc.AttrWithCompletion->getArgs(), /*implicit=*/true);
      swift::typeCheckASTNodeAtLoc(
          TypeCheckASTNodeAtLocContext::node(Desc.CurDeclContext, Call),
          CompletionLoc);
    }
  } else {
    swift::typeCheckASTNodeAtLoc(
        TypeCheckASTNodeAtLocContext::declContext(Desc.CurDeclContext),
        CompletionLoc);
  }
}

void CodeCompletionPerformer::postfixCompletion(SourceLoc CompletionLoc,
                                                bool MaybeFuncBody) {
  assert(Desc.CodeCompleteTokenExpr);
  assert(Desc.CurDeclContext);

  PostfixCompletionCallback Lookup(Desc.CodeCompleteTokenExpr,
                                   Desc.CurDeclContext);
  typeCheckWithLookup(Lookup, CompletionLoc);

  addKeywords(CompletionContext.getResultSink(), MaybeFuncBody);

  bool IncludeOperators = (Desc.Kind == CompletionKind::PostfixExpr);

  Lookup.collectResults(Desc.DotLoc, Desc.IsInsideObjCSelector,
                        IncludeOperators, Desc.HasSpace, CompletionContext);

  // Check if we are completing after a call that already has a trailing
  // closure. In that case, also suggest labels for additional trailing
  // closures.
  if (auto AE = dyn_cast<ApplyExpr>(Desc.ParsedExpr)) {
    if (AE->getArgs()->hasAnyTrailingClosures() &&
        Desc.Kind == CompletionKind::PostfixExpr) {
      ASTContext &Ctx = Desc.CurDeclContext->getASTContext();

      // Modify the call that has the code completion expression as an
      // additional argument, restore the original arguments afterwards.
      auto OriginalArgs = AE->getArgs();
      llvm::SmallVector<Argument> ArgsWithCC(OriginalArgs->begin(),
                                             OriginalArgs->end());
      auto CC =
          new (Ctx) CodeCompletionExpr(Desc.CodeCompleteTokenExpr->getLoc());
      ArgsWithCC.emplace_back(SourceLoc(), Identifier(), CC);
      auto ArgList =
          ArgumentList::create(Ctx, OriginalArgs->getLParenLoc(), ArgsWithCC,
                               OriginalArgs->getRParenLoc(),
                               OriginalArgs->getFirstTrailingClosureIndex(),
                               OriginalArgs->isImplicit());
      AE->setArgs(ArgList);
      SWIFT_DEFER { AE->setArgs(OriginalArgs); };

      // Perform argument label completions on the newly created call.
      ArgumentTypeCheckCompletionCallback Lookup(CC, Desc.CurDeclContext);

      llvm::SaveAndRestore<TypeCheckCompletionCallback *> CompletionCollector(
          Context.CompletionCallback, &Lookup);
      swift::typeCheckASTNodeAtLoc(
          TypeCheckASTNodeAtLocContext::node(Desc.CurDeclContext, AE),
          CompletionLoc);
      Lookup.collectResults(/*IsLabeledTrailingClosure=*/true, CompletionLoc,
                            Desc.CurDeclContext, CompletionContext);
    }
  }

  Consumer.handleResults(CompletionContext);
}

void CodeCompletionPerformer::unresolvedMemberCompletion(
    SourceLoc CompletionLoc, bool MaybeFuncBody) {
  assert(Desc.CodeCompleteTokenExpr);
  assert(Desc.CurDeclContext);

  UnresolvedMemberTypeCheckCompletionCallback Lookup(Desc.CodeCompleteTokenExpr,
                                                     Desc.CurDeclContext);
  typeCheckWithLookup(Lookup, CompletionLoc);

  addKeywords(CompletionContext.getResultSink(), MaybeFuncBody);
  Lookup.collectResults(Desc.CurDeclContext, Desc.DotLoc, CompletionContext);
  Consumer.handleResults(CompletionContext);
}

void CodeCompletionPerformer::keyPathExprCompletion(SourceLoc CompletionLoc,
                                                    bool MaybeFuncBody) {
  assert(Desc.CurDeclContext);

  // CodeCompletionCallbacks::completeExprKeyPath takes a \c KeyPathExpr,
  // so we can safely cast the \c Desc.ParsedExpr back to a \c KeyPathExpr.
  auto KeyPath = cast<KeyPathExpr>(Desc.ParsedExpr);
  KeyPathTypeCheckCompletionCallback Lookup(KeyPath);
  typeCheckWithLookup(Lookup, CompletionLoc);

  Lookup.collectResults(Desc.CurDeclContext, Desc.DotLoc, CompletionContext);
  Consumer.handleResults(CompletionContext);
}

void CodeCompletionPerformer::callCompletion(SourceLoc CompletionLoc,
                                             bool MaybeFuncBody) {
  assert(Desc.CodeCompleteTokenExpr);
  assert(Desc.CurDeclContext);
  ArgumentTypeCheckCompletionCallback Lookup(Desc.CodeCompleteTokenExpr,
                                             Desc.CurDeclContext);
  typeCheckWithLookup(Lookup, CompletionLoc);

  Lookup.collectResults(/*IsLabeledTrailingClosure=*/false, CompletionLoc,
                        Desc.CurDeclContext, CompletionContext);
  Consumer.handleResults(CompletionContext);
}

void CodeCompletionPerformer::globalCompletion(SourceLoc CompletionLoc,
                                               bool MaybeFuncBody) {
  assert(Desc.CurDeclContext);

  bool AddUnresolvedMemberCompletions = false;
  switch (Desc.Kind) {
  case CompletionKind::CaseStmtBeginning:
  case CompletionKind::ThenStmtExpr:
    AddUnresolvedMemberCompletions = true;
    break;
  default:
    break;
  }
  ExprTypeCheckCompletionCallback Lookup(Desc.CodeCompleteTokenExpr,
                                         Desc.CurDeclContext,
                                         AddUnresolvedMemberCompletions);
  if (Desc.CodeCompleteTokenExpr) {
    // 'Desc.CodeCompleteTokenExpr == nullptr' happens when completing e.g.
    //   var x: Int {
    //     get { ... }
    //     #^COMPLETE^#
    //   }
    // In this case we don't want to provide any expression results. We still
    // need to have a TypeCheckCompletionCallback so we can call
    // collectResults on it to collect the keyword results in the completion
    // context's result sink.
    typeCheckWithLookup(Lookup, CompletionLoc);
  }

  addKeywords(CompletionContext.getResultSink(), MaybeFuncBody);

  SourceLoc CCLoc = Context.SourceMgr.getIDEInspectionTargetLoc();
  Lookup.collectResults(CCLoc, CompletionContext);
  Consumer.handleResults(CompletionContext);
}

void CodeCompletionPerformer::afterPoundCompletion(SourceLoc CompletionLoc,
                                                   bool MaybeFuncBody) {
  assert(Desc.CodeCompleteTokenExpr);
  assert(Desc.CurDeclContext);

  AfterPoundExprCompletion Lookup(Desc.CodeCompleteTokenExpr,
                                  Desc.CurDeclContext, Desc.ParentStmtKind);
  typeCheckWithLookup(Lookup, CompletionLoc);

  addKeywords(CompletionContext.getResultSink(), MaybeFuncBody);

  Lookup.collectResults(CompletionContext);
  Consumer.handleResults(CompletionContext);
}

void CodeCompletionPerformer::perform() {
  CompletionContext.CodeCompletionKind = Desc.Kind;

  if (Desc.Kind == CompletionKind::None) {
    return;
  }

  bool MaybeFuncBody = true;
  if (Desc.CurDeclContext) {
    auto *CD = Desc.CurDeclContext->getLocalContext();
    if (!CD || CD->getContextKind() == DeclContextKind::Initializer ||
        CD->getContextKind() == DeclContextKind::TopLevelCodeDecl)
      MaybeFuncBody = false;
  }

  if (auto *DC = dyn_cast_or_null<DeclContext>(Desc.ParsedDecl)) {
    if (DC->isChildContextOf(Desc.CurDeclContext))
      Desc.CurDeclContext = DC;
  }

  assert(Desc.ParsedExpr || Desc.CurDeclContext);

  auto &Ctx = Desc.CurDeclContext->getASTContext();
  SourceLoc CompletionLoc = Desc.ParsedExpr
                                ? Desc.ParsedExpr->getLoc()
                                : Ctx.SourceMgr.getIDEInspectionTargetLoc();
  switch (Desc.Kind) {
  case CompletionKind::PostfixExpr:
  case CompletionKind::DotExpr: 
    postfixCompletion(CompletionLoc, MaybeFuncBody);
    return;
  case CompletionKind::UnresolvedMember:
    unresolvedMemberCompletion(CompletionLoc, MaybeFuncBody);
    return;
  case CompletionKind::KeyPathExprSwift:
    keyPathExprCompletion(CompletionLoc, MaybeFuncBody);
    return;
  case CompletionKind::CallArg:
    callCompletion(CompletionLoc, MaybeFuncBody);
    return;
  case CompletionKind::AccessorBeginning:
  case CompletionKind::CaseStmtBeginning:
  case CompletionKind::ForEachSequence:
  case CompletionKind::PostfixExprBeginning:
  case CompletionKind::StmtOrExpr:
  case CompletionKind::ReturnStmtExpr:
  case CompletionKind::YieldStmtExpr:
  case CompletionKind::ThenStmtExpr:
    globalCompletion(CompletionLoc, MaybeFuncBody);
    return;
  case CompletionKind::AfterPoundExpr:
    afterPoundCompletion(CompletionLoc, MaybeFuncBody);
    return;
  default:
    break;
  }
  // FIXME: We ought to enable the below assertion to make sure expressions
  // are handled using solver-based completion, but that can be tripped up by
  // lookaheads in the parser (https://github.com/swiftlang/swift/issues/87338).
  //   ASSERT(!Desc.ParsedExpr ||
  //          Desc.Kind == CompletionKind::KeyPathExprObjC &&
  //              "Should use solver-based completion for expressions");

  // Add keywords even if type checking fails completely.
  addKeywords(CompletionContext.getResultSink(), MaybeFuncBody);

  if (!Desc.ParsedTypeLoc.isNull() && !typecheckParsedType())
    return;

  CompletionLookup Lookup(CompletionContext.getResultSink(), Context,
                          Desc.CurDeclContext, &CompletionContext);

  switch (Desc.Kind) {
  case CompletionKind::None:
  case CompletionKind::DotExpr:
  case CompletionKind::UnresolvedMember:
  case CompletionKind::KeyPathExprSwift:
  case CompletionKind::CallArg:
  case CompletionKind::StmtOrExpr:
  case CompletionKind::ForEachSequence:
  case CompletionKind::PostfixExprBeginning:
  case CompletionKind::AfterPoundExpr:
  case CompletionKind::AccessorBeginning:
  case CompletionKind::CaseStmtBeginning:
  case CompletionKind::PostfixExpr:
  case CompletionKind::ReturnStmtExpr:
  case CompletionKind::YieldStmtExpr:
  case CompletionKind::ThenStmtExpr:
    llvm_unreachable("should be already handled");
    return;

  case CompletionKind::KeyPathExprObjC: {
    if (Desc.DotLoc.isValid())
      Lookup.setHaveDot(Desc.DotLoc);
    Lookup.setIsKeyPathExpr();
    Lookup.includeInstanceMembers();

    // If we have a parsed expression we're doing member completion, otherwise
    // unqualified completion.
    if (auto *KeyPath = cast_or_null<KeyPathExpr>(Desc.ParsedExpr)) {
      // Compute the Obj-C string, which will also type-check the key path.
      (void)evaluateOrDefault(
          Ctx.evaluator, ObjCKeyPathStringRequest{KeyPath, Desc.CurDeclContext},
          nullptr);
      if (auto BaseTy = KeyPath->getComponents().back().getComponentType()) {
        // Use the Obj-C bridged type of the base if available.
        if (auto BridgedTy = Ctx.getBridgedToObjC(Desc.CurDeclContext, BaseTy))
          BaseTy = BridgedTy;

        if (isDynamicLookup(BaseTy))
          Lookup.setIsDynamicLookup();

        Lookup.getValueExprCompletions(BaseTy);
      }
    } else {
      Lookup.getValueCompletionsInDeclContext(CompletionLoc, KeyPathFilter,
                                              /*LiteralCompletions=*/false);
    }
    break;
  }

  case CompletionKind::TypePossibleFunctionParamBeginning:
  case CompletionKind::TypeDeclResultBeginning:
  case CompletionKind::TypeBeginning:
  case CompletionKind::TypeSimpleOrComposition:
  case CompletionKind::TypeSimpleBeginning: {
    auto Loc = Context.SourceMgr.getIDEInspectionTargetLoc();
    Lookup.getTypeCompletionsInDeclContext(Loc);
    Lookup.getSelfTypeCompletionInDeclContext(
        Loc, Desc.Kind == CompletionKind::TypeDeclResultBeginning);
    break;
  }

  case CompletionKind::TypeSimpleWithDot: {
    Lookup.setHaveDot(SourceLoc());
    Lookup.getTypeCompletions(Desc.ParsedTypeLoc.getType());
    break;
  }

  case CompletionKind::TypeSimpleWithoutDot: {
    Lookup.getTypeCompletions(Desc.ParsedTypeLoc.getType());
    break;
  }

  case CompletionKind::TypeSimpleInverted: {
    Lookup.getInvertedTypeCompletions();
    break;
  }

  case CompletionKind::NominalMemberBeginning: {
    CompletionOverrideLookup OverrideLookup(
        CompletionContext.getResultSink(), Context, Desc.CurDeclContext,
        Desc.ParsedKeywords, Desc.IntroducerLoc);
    OverrideLookup.getOverrideCompletions(SourceLoc());
    break;
  }

  case CompletionKind::AttributeBegin: {
    Lookup.getAttributeDeclCompletions(Desc.IsInSil, Desc.AttTargetDK);
    OptionSet<CustomAttributeKind> ExpectedCustomAttributeKinds;
    if (Desc.AttTargetDK) {
      switch (*Desc.AttTargetDK) {
      case DeclKind::Var:
        ExpectedCustomAttributeKinds |= CustomAttributeKind::GlobalActor;
        LLVM_FALLTHROUGH;
      case DeclKind::Param:
        ExpectedCustomAttributeKinds |= CustomAttributeKind::ResultBuilder;
        ExpectedCustomAttributeKinds |= CustomAttributeKind::PropertyWrapper;
        break;
      case DeclKind::Func:
        ExpectedCustomAttributeKinds |= CustomAttributeKind::ResultBuilder;
        ExpectedCustomAttributeKinds |= CustomAttributeKind::GlobalActor;
        break;
      default:
        break;
      }

      switch (*Desc.AttTargetDK) {
      case DeclKind::Var:
      case DeclKind::Subscript:
        ExpectedCustomAttributeKinds |= CustomAttributeKind::VarMacro;
        break;
      case DeclKind::Struct:
      case DeclKind::Class:
      case DeclKind::Protocol:
      case DeclKind::Enum:
      case DeclKind::Extension:
        ExpectedCustomAttributeKinds |= CustomAttributeKind::ContextMacro;
        break;
      default:
        break;
      }
      if (*Desc.AttTargetDK != DeclKind::Param) {
        ExpectedCustomAttributeKinds |= CustomAttributeKind::DeclMacro;
      }
      if (AbstractFunctionDecl::isKind(*Desc.AttTargetDK))
        ExpectedCustomAttributeKinds |= CustomAttributeKind::FunctionMacro;
    } else {
      // If we don't know on which decl kind we are completing, suggest all
      // attribute kinds.
      ExpectedCustomAttributeKinds |= CustomAttributeKind::PropertyWrapper;
      ExpectedCustomAttributeKinds |= CustomAttributeKind::ResultBuilder;
      ExpectedCustomAttributeKinds |= CustomAttributeKind::GlobalActor;
      ExpectedCustomAttributeKinds |= CustomAttributeKind::VarMacro;
      ExpectedCustomAttributeKinds |= CustomAttributeKind::ContextMacro;
      ExpectedCustomAttributeKinds |= CustomAttributeKind::DeclMacro;
      ExpectedCustomAttributeKinds |= CustomAttributeKind::FunctionMacro;
    }

    Lookup.setExpectedTypes(/*Types=*/{}, /*isImpliedResult=*/false,
                            /*preferNonVoid=*/false,
                            ExpectedCustomAttributeKinds);

    // TypeName at attribute position after '@'.
    // - VarDecl: Property Wrappers.
    // - ParamDecl/VarDecl/FuncDecl: Result Builders.
    if (!Desc.AttTargetDK || *Desc.AttTargetDK == DeclKind::Var ||
        *Desc.AttTargetDK == DeclKind::Param ||
        *Desc.AttTargetDK == DeclKind::Func)
      Lookup.getTypeCompletionsInDeclContext(
          Context.SourceMgr.getIDEInspectionTargetLoc());

    // Macro name at attribute position after '@'.
    CodeCompletionMacroRoles macroRoles =
        getCompletionMacroRoles(ExpectedCustomAttributeKinds);
    if (macroRoles) {
      Lookup.getMacroCompletions(macroRoles);
    }
    break;
  }
  case CompletionKind::AttributeDeclParen: {
    Lookup.getAttributeDeclParamCompletions(Desc.AttrKind, Desc.AttrParamIndex,
                                            Desc.AttrParamHasLabel);
    break;
  }
  case CompletionKind::PoundAvailablePlatform: {
    Lookup.getPoundAvailablePlatformCompletions();
    break;
  }
  case CompletionKind::Import: {
    if (Desc.DotLoc.isValid())
      Lookup.addSubModuleNames(Desc.SubModuleNameVisibilityPairs);
    else
      Lookup.addImportModuleNames();
    break;
  }
  case CompletionKind::FileDefault: {
    Lookup.addFileDefaultSpecifiers();
    break;
  }
  case CompletionKind::AfterPoundDirective: {
    addPoundDirectives(CompletionContext.getResultSink());

    CodeCompletionMacroRoles roles;
    if (!Desc.CurDeclContext || !Desc.CurDeclContext->isTypeContext()) {
      roles |= CodeCompletionMacroRole::Expression;
      roles |= CodeCompletionMacroRole::CodeItem;
    }
    roles |= CodeCompletionMacroRole::Declaration;
    Lookup.getMacroCompletions(roles);

    // FIXME: Add pound expressions (e.g. '#selector()') if it's at statements
    // position.
    break;
  }

  case CompletionKind::PlatformConditon: {
    addPlatformConditions(CompletionContext.getResultSink());
    addConditionalCompilationFlags(Desc.CurDeclContext->getASTContext(),
                                   CompletionContext.getResultSink());
    break;
  }

  case CompletionKind::GenericRequirement: {
    auto Loc = Context.SourceMgr.getIDEInspectionTargetLoc();
    Lookup.getGenericRequirementCompletions(Desc.CurDeclContext, Loc);
    break;
  }
  case CompletionKind::PrecedenceGroup:
    Lookup.getPrecedenceGroupCompletions(Desc.PrecedenceGroupKind);
    break;
  case CompletionKind::StmtLabel: {
    SourceLoc Loc = Context.SourceMgr.getIDEInspectionTargetLoc();
    Lookup.getStmtLabelCompletions(Loc,
                                   Desc.ParentStmtKind == StmtKind::Continue);
    break;
  }
  case CompletionKind::TypeAttrBeginning:
  case CompletionKind::TypeAttrInheritanceBeginning: {
    Lookup.getTypeAttributeKeywordCompletions(Desc.Kind);

    // Type names at attribute position after '@'.
    Lookup.getTypeCompletionsInDeclContext(
        Context.SourceMgr.getIDEInspectionTargetLoc());
    break;
  }
  case CompletionKind::OptionalBinding: {
    SourceLoc Loc = Context.SourceMgr.getIDEInspectionTargetLoc();
    Lookup.getOptionalBindingCompletions(Loc);
    break;
  }

  case CompletionKind::AfterIfStmtElse:
  case CompletionKind::CaseStmtKeyword:
  case CompletionKind::EffectsSpecifier:
  case CompletionKind::ForEachPatternBeginning:
  case CompletionKind::ForEachInKw:
    // Handled earlier by keyword completions.
    break;
  }

  collectCompletionResults(CompletionContext, Lookup, Desc.CurDeclContext,
                           *Lookup.getExpectedTypeContext(),
                           Lookup.canCurrDeclContextHandleAsync());
  Consumer.handleResults(CompletionContext);
}

void CodeCompletionCallbacksImpl::readyForTypeChecking(SourceFile *SrcFile) {
  Desc.ParsedDecl = ParsedDecl;
  Desc.IsInsideObjCSelector = isInsideObjCSelector();
  CodeCompletionPerformer(CompletionContext, Consumer, Context, std::move(Desc))
      .perform();
}

namespace {
class CodeCompletionCallbacksFactoryImpl
    : public IDEInspectionCallbacksFactory {
  CodeCompletionContext &CompletionContext;
  CodeCompletionConsumer &Consumer;

public:
  CodeCompletionCallbacksFactoryImpl(CodeCompletionContext &CompletionContext,
                                     CodeCompletionConsumer &Consumer)
      : CompletionContext(CompletionContext), Consumer(Consumer) {}

  Callbacks createCallbacks(Parser &P) override {
    auto callbacks = std::make_shared<CodeCompletionCallbacksImpl>(
        P, CompletionContext, Consumer);
    return {callbacks, callbacks};
  }
};
} // end anonymous namespace

IDEInspectionCallbacksFactory *
swift::ide::makeCodeCompletionCallbacksFactory(
    CodeCompletionContext &CompletionContext,
    CodeCompletionConsumer &Consumer) {
  return new CodeCompletionCallbacksFactoryImpl(CompletionContext, Consumer);
}

void swift::ide::lookupCodeCompletionResultsFromModule(
    CodeCompletionResultSink &targetSink, const ModuleDecl *module,
    ArrayRef<std::string> accessPath, bool needLeadingDot,
    const SourceFile *SF) {
  // Use the SourceFile as the decl context, to avoid decl context specific
  // behaviors.
  CompletionLookup Lookup(targetSink, module->getASTContext(), SF);
  Lookup.lookupExternalModuleDecls(module, accessPath, needLeadingDot);
}
