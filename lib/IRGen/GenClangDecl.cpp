//===--- GenClangDecl.cpp - Swift IRGen for imported Clang declarations ---===//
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

#include "IRGenModule.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/ClangModuleLoader.h"
#include "swift/AST/DiagnosticsIRGen.h"
#include "swift/AST/Expr.h"
#include "swift/AST/IRGenOptions.h"
#include "swift/AST/ImportCache.h"
#include "swift/AST/Stmt.h"
#include "clang/AST/CXXInheritance.h"
#include "clang/AST/Decl.h"
#include "clang/AST/DeclCXX.h"
#include "clang/AST/DeclGroup.h"
#include "clang/AST/DeclTemplate.h"
#include "clang/AST/Expr.h"
#include "clang/AST/ExprCXX.h"
#include "clang/AST/ExternalASTSource.h"
#include "clang/AST/GlobalDecl.h"
#include "clang/AST/RecordLayout.h"
#include "clang/AST/RecursiveASTVisitor.h"
#include "clang/Basic/Module.h"
#include "clang/CodeGen/ModuleBuilder.h"
#include "clang/Sema/Sema.h"
#include "llvm/IR/Module.h"

using namespace swift;
using namespace irgen;

namespace {
class ClangDeclFinder
    : public clang::RecursiveASTVisitor<ClangDeclFinder> {
  std::function<void(const clang::Decl *)> callback;
  ClangModuleLoader *clangModuleLoader;

public:
  template <typename Fn>
  explicit ClangDeclFinder(Fn fn, ClangModuleLoader *clangModuleLoader)
      : callback(fn), clangModuleLoader(clangModuleLoader) {}

  bool VisitDeclRefExpr(clang::DeclRefExpr *DRE) {
    if (isa<clang::FunctionDecl>(DRE->getDecl()) ||
        isa<clang::VarDecl>(DRE->getDecl())) {
      callback(DRE->getDecl());
    }

    return true;
  }

  bool VisitMemberExpr(clang::MemberExpr *ME) {
    if (isa<clang::FunctionDecl>(ME->getMemberDecl()) ||
        isa<clang::VarDecl>(ME->getMemberDecl()) || 
        isa<clang::FieldDecl>(ME->getMemberDecl())) {
      callback(ME->getMemberDecl());
    }
    return true;
  }

  bool VisitFunctionDecl(clang::FunctionDecl *functionDecl) {
    for (auto paramDecl : functionDecl->parameters()) {
      if (paramDecl->hasDefaultArg()) {
        if (FuncDecl *defaultArgGenerator =
                clangModuleLoader->getDefaultArgGenerator(paramDecl)) {
          // Deconstruct the Swift function that was created in
          // SwiftDeclSynthesizer::makeDefaultArgument and extract the
          // underlying Clang function that was also synthesized.
          BraceStmt *body = defaultArgGenerator->getTypecheckedBody();
          auto returnStmt =
              cast<ReturnStmt>(cast<Stmt *>(body->getSingleActiveElement()));
          auto callExpr = cast<CallExpr>(returnStmt->getResult());
          auto calledFuncDecl = cast<FuncDecl>(callExpr->getCalledValue());
          auto calledClangFuncDecl =
              cast<clang::FunctionDecl>(calledFuncDecl->getClangDecl());
          callback(calledClangFuncDecl);
        }
      }
    }

    return true;
  }

  bool VisitCXXConstructorDecl(clang::CXXConstructorDecl *CXXCD) {
    // Clang only defines a defaulted constructor, such as the copy constructor
    // of a lambda's closure type, once it is used. Until then there is no body
    // to walk, and recording it here would keep us from walking it after Clang
    // defines it. The expression that uses it records it instead.
    if (CXXCD->isDefaulted() && !CXXCD->hasBody())
      return true;
    callback(CXXCD);
    for (clang::CXXCtorInitializer *CXXCI : CXXCD->inits()) {
      if (clang::FieldDecl *FD = CXXCI->getMember()) {
        callback(FD);
        // A throwing constructor might throw after the field is initialized,
        // emitting additional cleanup code that destroys the field. Make sure
        // we record the destructor of the field in that case as it might need
        // to be potentially emitted.
        if (auto *recordType = FD->getType()->getAsCXXRecordDecl()) {
          if (auto *destructor = recordType->getDestructor()) {
            if (!destructor->isDeleted())
              callback(destructor);
          }
        }
      }
    }
    return true;
  }

  bool VisitCXXConstructExpr(clang::CXXConstructExpr *CXXCE) {
    callback(CXXCE->getConstructor());
    return true;
  }

  bool VisitCXXDeleteExpr(clang::CXXDeleteExpr *deleteExpr) {
    if (auto cxxRecord = deleteExpr->getDestroyedType()->getAsCXXRecordDecl())
      if (auto dtor = cxxRecord->getDestructor())
        callback(dtor);
    if (auto operatorDelete = deleteExpr->getOperatorDelete())
      callback(operatorDelete);
    return true;
  }

  bool VisitVarDecl(clang::VarDecl *VD) {
    if (auto cxxRecord = VD->getType()->getAsCXXRecordDecl())
      if (auto dtor = cxxRecord->getDestructor())
        callback(dtor);

    return true;
  }

  bool VisitCXXBindTemporaryExpr(clang::CXXBindTemporaryExpr *BTE) {
    // This is a temporary value with a custom destructor. C++ will implicitly
    // call the destructor at some point. Make sure we emit IR for it.
    callback(BTE->getTemporary()->getDestructor());
    return true;
  }

  bool VisitCXXNewExpr(clang::CXXNewExpr *NE) {
    callback(NE->getOperatorNew());
    return true;
  }

  bool VisitBindingDecl(clang::BindingDecl *BD) {
    if (auto *holdingVar = BD->getHoldingVar()) {
      if (holdingVar->hasInit())
        TraverseStmt(holdingVar->getInit());
    }
    return true;
  }

  bool VisitCXXInheritedCtorInitExpr(clang::CXXInheritedCtorInitExpr *CIE) {
    if (auto ctor = CIE->getConstructor())
      callback(ctor);
    return true;
  }

  // Do not traverse unevaluated expressions. Doing to might result in compile
  // errors if we try to instantiate an un-instantiatable template.

  bool TraverseCXXNoexceptExpr(clang::CXXNoexceptExpr *NEE) { return true; }

  bool TraverseCXXTypeidExpr(clang::CXXTypeidExpr *TIE) {
    if (TIE->isPotentiallyEvaluated())
      clang::RecursiveASTVisitor<ClangDeclFinder>::TraverseCXXTypeidExpr(TIE);
    return true;
  }

  bool TraverseRequiresExpr(clang::RequiresExpr *RE) { return true; }

  // Do not traverse type locs, as they might contain expressions that reference
  // code that should not be instantiated and/or emitted.
  bool TraverseTypeLoc(clang::TypeLoc TL, bool TraverseQualifier = true) {
    return true;
  }

  // IRGen only ever emits concrete declarations, never templates. We must not
  // descend into a template declaration at all.
  bool TraverseFunctionTemplateDecl(clang::FunctionTemplateDecl *) {
    return true;
  }
  bool TraverseClassTemplateDecl(clang::ClassTemplateDecl *) { return true; }
  bool TraverseVarTemplateDecl(clang::VarTemplateDecl *) { return true; }

  bool shouldVisitTemplateInstantiations() const { return true; }
  bool shouldVisitImplicitCode() const { return true; }
};

// Define \p decl if it is an inline C++ constructor that Clang has declared but
// not defined, such as a defaulted or inheriting constructor, so that its body
// can be emitted. Diagnoses errors in that definition.
void defineConstructorIfNeeded(IRGenModule &IGM, const clang::Decl *decl) {
  auto *ctor = dyn_cast<clang::CXXConstructorDecl>(decl);
  if (!ctor || ctor->hasBody() || !ctor->isInlined())
    return;

  auto *loader = IGM.Context.getClangModuleLoader();
  clang::DiagnosticErrorTrap trap(loader->getClangSema().getDiagnostics());
  loader->defineConstructorIfNeeded(ctor);
  if (trap.hasErrorOccurred())
    IGM.Context.Diags.diagnose(
        loader->importSourceLocation(ctor->getLocation()),
        diag::failed_emit_cxx_constructor, ctor->getParent());
}

// If any (re)declaration of `decl` contains executable code, returns that
// redeclaration; otherwise, returns nullptr.
// In the case of a function, executable code is contained in the function
// definition. In the case of a variable, executable code can be contained in
// the initializer of the variable.
clang::Decl *getDeclWithExecutableCode(clang::Sema &clangSema,
                                       clang::Decl *decl) {
  if (auto fd = dyn_cast<clang::FunctionDecl>(decl)) {
    const clang::FunctionDecl *definition;
    if (fd->hasBody(definition)) {
      return const_cast<clang::FunctionDecl *>(definition);
    }

    // If this is a potentially not-yet-instantiated template, we might
    // still have a body.
    if (fd->getTemplateInstantiationPattern())
      return fd;

    // If this is a defaulted comparison op, we will have body once we define
    // it.
    if (fd->isDefaulted() && !fd->isDeleted() &&
        fd->getDefaultedComparisonKind() !=
            clang::DefaultedComparisonKind::None)
      return fd;
  } else if (auto vd = dyn_cast<clang::VarDecl>(decl)) {
    clang::VarDecl *initializingDecl = vd->getInitializingDeclaration();
    if (initializingDecl) {
      return initializingDecl;
    }
  } else if (auto fd = dyn_cast<clang::FieldDecl>(decl)) {
    if(fd->hasInClassInitializer()) {
      return fd;
    }
  }
  return nullptr;
}

} // end anonymous namespace

void IRGenModule::emitClangDecl(const clang::Decl *decl) {
  // Ignore this decl if we've seen it before.
  if (!GlobalClangDecls.insert(decl->getCanonicalDecl()).second)
    return;

  ClangModuleLoader *clangModuleLoader = Context.getClangModuleLoader();
  auto &clangSema = clangModuleLoader->getClangSema();

  defineConstructorIfNeeded(*this, decl);

  // Fast path for the case where `decl` doesn't contain executable code, so it
  // can't reference any other declarations that we would need to emit.
  if (getDeclWithExecutableCode(clangSema, const_cast<clang::Decl *>(decl)) ==
      nullptr) {
    ClangCodeGen->HandleTopLevelDecl(
                          clang::DeclGroupRef(const_cast<clang::Decl*>(decl)));
    return;
  }

  SmallVector<const clang::Decl *, 8> stack;
  stack.push_back(decl);

  auto callback = [&](const clang::Decl *D) {
    for (auto *DC = D->getDeclContext();; DC = DC->getParent()) {
      // Check that this is not a local declaration inside a function.
      if (DC->isFunctionOrMethod()) {
        return;
      }
      if (DC->isFileContext()) {
        break;
      }
      if (isa<clang::TagDecl>(DC)) {
        break;
      }
      if (isa<clang::LinkageSpecDecl>(DC)) {
        break;
      }
      D = cast<const clang::Decl>(DC);
    }
    if (!GlobalClangDecls.insert(D->getCanonicalDecl()).second) {
      return;
    }

    stack.push_back(D);
  };

  ClangDeclFinder refFinder(callback, clangModuleLoader);

  while (!stack.empty()) {
    auto *next = const_cast<clang::Decl *>(stack.pop_back_val());

    // If this is a static member of a class, it might be defined out of line.
    // If the class is templated, the definition of its static member might be
    // templated as well. If it is, instantiate it here.
    if (auto var = dyn_cast<clang::VarDecl>(next)) {
      if (var->isStaticDataMember() &&
          var->getTemplateSpecializationKind() ==
              clang::TemplateSpecializationKind::TSK_ImplicitInstantiation)
        clangSema.InstantiateVariableDefinition(var->getLocation(), var);
    }

    // If a function calls another method in a class template specialization, we
    // need to instantiate that other function. Do that here.
    if (auto *fn = dyn_cast<clang::FunctionDecl>(next)) {
      // Make sure that this method is part of a class template specialization.
      if (fn->getTemplateInstantiationPattern())
        clangSema.InstantiateFunctionDefinition(fn->getLocation(), fn);

      // Defaulted comparison operators (e.g. `operator== ... = default`) don't
      // have a body until explicitly defined. Define them here.
      if (fn->isDefaulted() && !fn->isDeleted() &&
          !fn->doesThisDeclarationHaveABody()) {
        auto DCK = fn->getDefaultedComparisonKind();
        if (DCK != clang::DefaultedComparisonKind::None)
          clangSema.DefineDefaultedComparison(fn->getLocation(), fn, DCK);
      }

      defineConstructorIfNeeded(*this, fn);
    }

    if (clang::Decl *executableDecl =
            getDeclWithExecutableCode(clangSema, next)) {
      refFinder.TraverseDecl(executableDecl);
      next = executableDecl;
    }

    // Unfortunately, implicitly defined CXXDestructorDecls don't have a real
    // body, so we need to traverse these manually.
    if (auto *dtor = dyn_cast<clang::CXXDestructorDecl>(next)) {
      if (dtor->isImplicit() && dtor->isDefaulted() && !dtor->isDeleted() &&
          !dtor->doesThisDeclarationHaveABody())
        clangSema.DefineImplicitDestructor(dtor->getLocation(), dtor);

      if (dtor->isImplicit() || dtor->hasBody()) {
        auto cxxRecord = dtor->getParent();

        for (auto field : cxxRecord->fields()) {
          if (auto fieldCxxRecord = field->getType()->getAsCXXRecordDecl())
            if (auto *fieldDtor = fieldCxxRecord->getDestructor())
              callback(fieldDtor);
        }

        for (auto base : cxxRecord->bases()) {
          if (auto baseCxxRecord = base.getType()->getAsCXXRecordDecl())
            if (auto *baseDtor = baseCxxRecord->getDestructor())
              callback(baseDtor);
        }
      }
    }

    // If something from a C++ class is used, emit all virtual methods of this
    // class because they might be emitted in the vtable even if not used
    // directly from Swift.
    if (auto *record = dyn_cast<clang::CXXRecordDecl>(next->getDeclContext())) {
      if (auto *destructor = record->getDestructor()) {
        // Ensure virtual destructors have the body defined, even if they're
        // not used directly, as they might be referenced by the emitted vtable.
        if (destructor->isVirtual() && !destructor->isDeleted())
          ensureImplicitCXXDestructorBodyIsDefined(destructor);
      }
      for (auto *method : record->methods()) {
        if (!method->isVirtual())
          continue;
        // Clang only defines a defaulted assignment operator once it is used.
        // Until then there is no body to emit, and recording it here would keep
        // us from emitting it after Clang defines it.
        if ((method->isCopyAssignmentOperator() ||
             method->isMoveAssignmentOperator()) &&
            method->isDefaulted() && !method->hasBody())
          continue;
        callback(method);
      }
    }

    if (auto var = dyn_cast<clang::VarDecl>(next))
      if (!var->isFileVarDecl())
        continue;
    if (isa<clang::FieldDecl>(next)) {
      continue;
    }

    ClangCodeGen->HandleTopLevelDecl(clang::DeclGroupRef(next));
  }
}

/// Emit the functions that the vtable of \p record names, which are the ones
/// that `Sema::MarkVirtualMembersReferenced` marks.
static void emitFinalOverriders(IRGenModule &IGM,
                                const clang::CXXRecordDecl *record) {
  clang::CXXFinalOverriderMap finalOverriders;
  record->getFinalOverriders(finalOverriders);
  for (const auto &overridden : finalOverriders) {
    for (const auto &subobject : overridden.second) {
      const auto *method = subobject.second.front().Method;
      if (!method->isPureVirtual())
        IGM.emitClangDecl(method);
    }
  }

  // The VTT names the construction vtables of the bases with virtual bases.
  if (record->getNumVBases() == 0)
    return;
  for (const auto &base : record->bases()) {
    const auto *baseRecord = base.getType()->castAsCXXRecordDecl();
    if (baseRecord->getNumVBases() != 0)
      emitFinalOverriders(IGM, baseRecord);
  }
}

/// Define and emit the functions that a vtable names, for a class whose
/// \p keyFunction is implemented in Swift. Clang's Sema does this when it sees
/// the definition of a key function, which it never does for this one.
void IRGenModule::emitCXXVTableMembers(
    const clang::CXXMethodDecl *keyFunction) {
  const auto *record = keyFunction->getParent();
  // Define the defaulted members before any of them is emitted.
  Context.getClangModuleLoader()->getClangSema().MarkVirtualMembersReferenced(
      keyFunction->getLocation(), record);
  emitFinalOverriders(*this, record);
}

void IRGenModule::emitClangModuleInitializers() {
  if (!Context.LangOpts.EnableCXXInterop)
    return;

  auto &clangContext = *const_cast<clang::ASTContext *>(ClangASTContext);
  bool emitStrongExternal =
      Context.LangOpts.hasFeature(Feature::EmitAllClangModuleInitializers);

  llvm::SmallPtrSet<clang::Module *, 16> visited;

  // Like Clang CodeGen, emit each module's initializers in order and visit an
  // imported module at its ImportDecl, so initializers run in the order they
  // would if the headers were included textually.
  std::function<void(clang::Module *)> visit = [&](auto *mod) {
    if (!mod || !visited.insert(mod).second)
      return;

    for (clang::Decl *init : clangContext.getModuleInitializers(mod)) {
      if (auto *importDecl = dyn_cast<clang::ImportDecl>(init)) {
        visit(importDecl->getImportedModule());
        continue;
      }

      // Clang lists strong external definitions because another TU might
      // need the symbol, not for their initializers. Emitting them would
      // duplicate the definition in the library that owns the header.
      if (auto *var = dyn_cast<clang::VarDecl>(init);
          var && !emitStrongExternal &&
          !clang::isDiscardableGVALinkage(
              clangContext.GetGVALinkageForVariable(var))) {
        continue;
      }

      emitClangDecl(init);
    }

    // Like Clang, skip explicit submodules; they must be imported explicitly.
    for (clang::Module *submodule : mod->submodules()) {
      if (!submodule->IsExplicit)
        visit(submodule);
    }
  };

  SmallVector<ImportedModule, 8> imports;
  getSwiftModule()->getImportedModules(imports,
                                       ModuleDecl::getImportFilterLocal());
  for (auto &import : imports) {
    visit(const_cast<clang::Module *>(
        import.importedModule->findUnderlyingClangModule()));
  }
}

llvm::Constant *
IRGenModule::getAddrOfClangGlobalDecl(clang::GlobalDecl global,
                                      ForDefinition_t forDefinition) {
  // Register the decl with the clang code generator.
  if (auto decl = global.getDecl())
    emitClangDecl(decl);

  return ClangCodeGen->GetAddrOfGlobal(global, (bool) forDefinition);
}

/// Clang declares the symbols referenced by the bodies of inline functions
/// from headers itself, so IRGen never gets to give them weak linkage. Weakly
/// link any of those that are declared in a module imported @_weakLinked.
static void weakLinkClangDeclsFromWeakLinkedModules(IRGenModule &IGM) {
  // Clang submodules are represented by their top-level module.
  llvm::SmallPtrSet<const clang::Module *, 4> weakLinkedModules;
  auto &ctx = IGM.Context;
  for (auto *module : ctx.getImportCache().getWeakImports(IGM.getSwiftModule()))
    if (auto *clangModule = module->findUnderlyingClangModule())
      weakLinkedModules.insert(clangModule);

  if (weakLinkedModules.empty())
    return;

  for (llvm::GlobalValue &global : IGM.Module.global_values()) {
    // Only strong references to symbols defined elsewhere can become weak.
    if (!global.isDeclaration() || !global.hasExternalLinkage())
      continue;

    // Null for symbols that were not emitted for a Clang declaration.
    auto *decl = IGM.ClangCodeGen->GetDeclForMangledName(global.getName());
    if (!decl)
      continue;

    // Check every redeclaration so that the result doesn't depend on which
    // one Clang deserialized first.
    // Weak is safe when also declared by a strong module; it binds if present.
    if (llvm::any_of(decl->redecls(), [&](const clang::Decl *redecl) {
          auto *module =
              ctx.getClangModuleLoader()->getClangOwningModule(redecl);
          return module &&
                 weakLinkedModules.contains(module->getTopLevelModule());
        }))
      global.setLinkage(llvm::GlobalValue::ExternalWeakLinkage);
  }
}

/// Detect the unusual situation where an inline builtin is shadowed by a
/// non-inline declaration. In that case, the external one should be used
/// everywhere, matching Clang and GCC's behavior.
static bool onlyHasInlineBuiltinDeclaration(const clang::FunctionDecl *fd) {
  for (auto *pd = fd; pd; pd = pd->getPreviousDecl())
    if (!pd->isInlineBuiltinDeclaration())
      return false;
  return true;
}

llvm::Function *
IRGenModule::getAddrOfClangInlineBuiltinClone(const clang::FunctionDecl *fd,
                                              ForDefinition_t forDefinition) {
  // Lookup code taken from Clang; introduced in llvm/llvm-project@0f0e31c

  if (!fd->isInlineBuiltinDeclaration() || !onlyHasInlineBuiltinDeclaration(fd))
    return nullptr;

  auto *addr = getAddrOfClangGlobalDecl(clang::GlobalDecl(fd), forDefinition);
  auto *fn = dyn_cast<llvm::Function>(addr->stripPointerCasts());
  if (!fn)
    return nullptr;

  llvm::SmallString<64> cloneName{fn->getName()};
  cloneName += ".inline";
  if (auto *clone = Module.getFunction(cloneName))
    return clone;

  // The clone may not exist yet if the body hasn't been emitted. We can declare
  // it ahead of time in that case.
  auto *clone = llvm::Function::Create(
      fn->getFunctionType(), llvm::GlobalValue::InternalLinkage,
      fn->getAddressSpace(), cloneName, &Module);
  clone->addFnAttr(llvm::Attribute::AlwaysInline);
  return clone;
}

void IRGenModule::finalizeClangCodeGen() {
  if (Triple.isWindowsMSVCEnvironment() || Triple.isWindowsItaniumEnvironment() ||
      IRGen.Opts.LLVMLTOKind != IRGenLLVMLTOKind::None) {
    // Ensure that code is emitted for any `PragmaCommentDecl`s. (These are
    // always guaranteed to be directly below the TranslationUnitDecl.)
    // In Clang, this happens automatically during the Sema phase, but here we
    // need to take care of it manually because our Clang CodeGenerator is not
    // attached to Clang Sema as an ASTConsumer.
    const auto *TU = ClangASTContext->getTranslationUnitDecl();

    // Avoid iterating TU->decls(): it's expensive (it deserializes every
    // top-level decl of every loaded clang module).  Rely on the fact that
    // module files record the kind of each top-level decl, instead, and
    // deserialize only those we are interested in.  Note that the order below
    // matches the order obtained from TU->decls().

    // First, emit the `PragmaCommentDecl`s from serialized AST files.
    if (auto *source = ClangASTContext->getExternalSource();
        source && TU->hasExternalLexicalStorage()) {
      SmallVector<clang::Decl *, 16> fromModuleFiles;
      {
        clang::ExternalASTSource::Deserializing deserializing(source);
        source->FindExternalLexicalDecls(
            TU,
            [](clang::Decl::Kind kind) {
              return clang::PragmaCommentDecl::classofKind(kind);
            },
            fromModuleFiles);
      }
      for (const auto *D : fromModuleFiles)
        emitClangDecl(D);
    }

    // Then emit the `PragmaCommentDecl`s from parsed files.
    for (const auto *D : TU->noload_decls()) {
      if (const auto *PCD = dyn_cast<clang::PragmaCommentDecl>(D)) {
        emitClangDecl(PCD);
      }
    }
  }

  ClangCodeGen->HandleTranslationUnit(
      *const_cast<clang::ASTContext *>(ClangASTContext));

  if (ClangCodeGen->GetModule())
    weakLinkClangDeclsFromWeakLinkedModules(*this);
}

void IRGenModule::ensureImplicitCXXDestructorBodyIsDefined(
    clang::CXXDestructorDecl *destructor) {
  if (destructor->isUserProvided() ||
      destructor->doesThisDeclarationHaveABody())
    return;
  assert(!destructor->isDeleted() &&
         "Swift cannot handle a type with no known destructor.");
  // Make sure we define the destructor so we have something to call.
  auto &sema = Context.getClangModuleLoader()->getClangSema();
  sema.DefineImplicitDestructor(clang::SourceLocation(), destructor);
}

/// Retrieves the base classes of a C++ struct/class ordered by their offset in
/// the derived type's memory layout.
SmallVector<CXXBaseRecordLayout, 1>
irgen::getBasesAndOffsets(const clang::CXXRecordDecl *decl) {
  auto &layout = decl->getASTContext().getASTRecordLayout(decl);

  // Collect the offsets and sizes of base classes within the memory layout
  // of the derived class.
  SmallVector<CXXBaseRecordLayout, 1> baseOffsetsAndSizes;
  for (auto base : decl->bases()) {
    if (base.isVirtual())
      continue;

    auto baseType = base.getType().getCanonicalType();
    auto baseRecordType = cast<clang::RecordType>(baseType);
    auto baseRecord = baseRecordType->getAsCXXRecordDecl();
    assert(baseRecord && "expected a base C++ record");

    if (baseRecord->isEmpty())
      continue;

    auto offset = Size(layout.getBaseClassOffset(baseRecord).getQuantity());
    // A base type might have different size and data size (sizeof != dsize).
    // Make sure we are using data size here, since fields of the derived type
    // might be packed into the base's tail padding.
    auto size = Size(decl->getASTContext()
                         .getTypeInfoDataSizeInChars(baseType)
                         .Width.getQuantity());

    baseOffsetsAndSizes.push_back({baseRecord, offset, size});
  }

  // In C++, base classes might get reordered if the primary base was not
  // the first base type on the declaration of the class.
  llvm::sort(baseOffsetsAndSizes, [](const CXXBaseRecordLayout &lhs,
                                     const CXXBaseRecordLayout &rhs) {
    return lhs.offset < rhs.offset;
  });

  return baseOffsetsAndSizes;
}
