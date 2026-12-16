//===--- TypeCheckScopeRestrictions.cpp - Scopes in signatures ------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// Resolves the scopes written in function signatures into their types, and
// computes the scope parameters of nominal types.
//
// Each function type in a signature binds scope parameters: its explicitly
// named `@_scopeParams`, then the implicit access scopes the signature refers
// to.
//
// Methods have curried signatures, `(Self) -> (Params) -> Result`. The
// outer function type binds the scope parameters of `self`'s type, then
// `&self`.
//
// Each call to an initializer can produce a value with different scopes, so
// unlike methods its inner function type binds the scope parameters of `self`'s
// type, ahead of its `@_scopeParams`.
//
// The scopes of parameters' accesses are determined syntactically to avoid
// cycles, which we will need to revisit to support elision in types.
//
//===----------------------------------------------------------------------===//

#include "TypeCheckType.h"
#include "TypeChecker.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/Attr.h"
#include "swift/AST/DiagnosticsSema.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/ScopeRestrictions.h"
#include "swift/AST/TypeCheckRequests.h"
#include "swift/AST/TypeRepr.h"
#include "swift/AST/TypeWalker.h"
#include "llvm/ADT/SmallBitVector.h"
#include "llvm/ADT/SmallVectorExtras.h"

using namespace swift;

/// Whether a parameter is borrowed or mutated for the call rather than
/// consumed, so that it has an access scope.
static bool hasAccess(ParamDecl *param) {
  return param->getLoweredOwnership() != LoweredOwnership::Owned;
}

bool swift::resolvesScopesInSignature(AbstractFunctionDecl *fn) {
  if (!scopeRestrictionsEnabled(fn))
    return false;
  // TODO: Support accessors, whose parameters are consumed by default.
  if (isa<AccessorDecl>(fn))
    return false;
  // Deserialized functions have no written signature.
  return fn->getParentSourceFile() != nullptr;
}

/// Whether \p fn can leave out the scopes of its types. Scopes aren't part of
/// the ABI, so an ABI-only declaration doesn't need to saturate types with
/// scopes. Avoid diagnosing missing scopes when this is true!
static bool canOmitScopes(AbstractFunctionDecl *fn) {
  return !ABIRoleInfo(fn).providesAPI();
}

//===----------------------------------------------------------------------===//
// MARK: - The syntax of signatures
//===----------------------------------------------------------------------===//

/// Peel off a layer of attribute, specifier, or parens from \p repr.
///
/// TODO: Share this with the other code that looks through these, as a
/// `TypeRepr` method since otherwise new wrappers are unevenly supported...
static TypeRepr *getWrappedRepr(TypeRepr *repr) {
  if (auto *attributed = dyn_cast<AttributedTypeRepr>(repr))
    return attributed->getTypeRepr();
  if (auto *specifier = dyn_cast<SpecifierTypeRepr>(repr))
    return specifier->getBase();
  if (auto *nonsending = dyn_cast<NonisolatedNonsendingTypeRepr>(repr))
    return nonsending->getBase();
  if (repr->isParenType())
    return repr->getWithoutParens();
  return nullptr;
}

static TypeRepr *lookThroughAllWrappers(TypeRepr *repr) {
  while (auto *wrapped = getWrappedRepr(repr))
    repr = wrapped;
  return repr;
}

/// Get the scope parameters that `@_scopeParams` declares on \p decl.
static ScopeParamNames getWrittenScopeParams(const Decl *decl) {
  if (auto *attr = decl->getAttrs().getAttribute<ScopeParamsAttr>())
    return attr->getParamList()->getParams();
  return {};
}

/// Find the index of scope \p name in \p params.
static std::optional<unsigned> findScopeParam(ScopeParamNames params,
                                              ScopeName name) {
  auto found =
      llvm::find_if(params, [name](auto &param) { return param.Item == name; });
  if (found == params.end())
    return std::nullopt;
  return found - params.begin();
}

/// Find the index of identifier \p name in the params of \p fn.
static std::optional<unsigned> findParam(AbstractFunctionDecl *fn,
                                         Identifier name) {
  for (auto [index, param] : llvm::enumerate(*fn->getParameters()))
    if (param->getParameterName() == name)
      return index;
  return std::nullopt;
}

/// Find the index of the param of \p fn whose access \p scope is, if it's one.
static std::optional<unsigned> findAccessedParam(AbstractFunctionDecl *fn,
                                                 ScopeRepr scope) {
  if (scope.getKind() != ScopeRepr::Kind::AccessedValue)
    return std::nullopt;
  return findParam(fn, scope.getAccessedValue());
}

/// Get the types written for \p fn's parameters and result, leaving out an
/// opaque result type.
static SmallVector<TypeRepr *> getSignatureReprs(AbstractFunctionDecl *fn) {
  SmallVector<TypeRepr *> reprs;
  for (auto *param : *fn->getParameters())
    if (auto *repr = param->getTypeRepr())
      reprs.push_back(repr);
  // TODO: Resolve scopes in an opaque result type.
  if (auto *func = dyn_cast<FuncDecl>(fn))
    if (auto *repr = func->getResultTypeRepr())
      if (!func->getOpaqueResultTypeRepr())
        reprs.push_back(repr);
  return reprs;
}

/// Get the `@_scoped`s and `@_accessScope`s written anywhere in \p reprs.
///
/// This wants to be a generator...
static SmallVector<TypeAttribute *, 4>
getScopeAttrs(ArrayRef<TypeRepr *> reprs) {
  SmallVector<TypeAttribute *, 4> attrs;
  for (auto *repr : reprs)
    repr->findIf([&](TypeRepr *nested) {
      if (auto *attributed = dyn_cast<AttributedTypeRepr>(nested))
        for (auto attr : attributed->getAttrs())
          if (auto *typeAttr = dyn_cast_if_present<TypeAttribute *>(attr))
            if (isa<ScopedTypeAttr, AccessScopeTypeAttr>(typeAttr))
              attrs.push_back(typeAttr);
      return false;
    });
  return attrs;
}

/// Get the scopes that \p attr refers to.
static SmallVector<ScopeRepr, 2> getWrittenScopes(TypeAttribute *attr) {
  if (auto *scoped = dyn_cast<ScopedTypeAttr>(attr))
    return llvm::map_to_vector<2>(scoped->getRestrictions(),
                                  &ScopeRestrictionRepr::getScope);
  if (auto *access = dyn_cast<AccessScopeTypeAttr>(attr))
    return {access->getScope()};
  return {};
}

/// Find the `@_accessScope` that binds the access of a parameter of type
/// \p repr, if one is written. Diagnoses and invalidates repeated or illegal
/// access scopes.
static AccessScopeTypeAttr *getAccessBinding(DiagnosticEngine &diags,
                                             TypeRepr *repr) {
  AccessScopeTypeAttr *binding = nullptr;
  for (auto *layer = repr; layer; layer = getWrappedRepr(layer)) {
    auto *attributed = dyn_cast<AttributedTypeRepr>(layer);
    if (!attributed)
      continue;
    auto *access = cast_or_null<AccessScopeTypeAttr>(
        attributed->get(TypeAttrKind::AccessScope));
    if (!access)
      continue;
    if (!binding) {
      binding = access;
    } else if (!access->isInvalid()) {
      diags.diagnose(access->getAttrLoc(),
                     diag::access_scope_bound_repeatedly);
      access->setInvalid();
    }
  }
  if (!binding)
    return nullptr;

  auto scope = binding->getScope();
  if (!binding->isInvalid() && scope.getKind() == ScopeRepr::Kind::Immortal) {
    // TODO: Support accesses that may last forever, like borrows of globals.
    diags.diagnose(scope.getLoc(), diag::access_scope_immortal_unsupported);
    binding->setInvalid();
  }
  return binding;
}

//===----------------------------------------------------------------------===//
// MARK: - Binders
//===----------------------------------------------------------------------===//

/// Get the names of \p nominal's scope parameters. The name at index `i`
/// corresponds to scope parameter `i` in its scope signature.
static ScopeParamNames getScopeParamNames(NominalTypeDecl *nominal) {
  auto signature = nominal->getScopeSignature();
  // A type whose `@_scopeParams` is rejected has no scope parameters.
  if (signature.empty())
    return {};
  auto names = getWrittenScopeParams(nominal);
  ASSERT(names.size() == signature.getNumParams() &&
         "a type's scope signature has its written scope parameters");
  return names;
}

/// Get the scope parameters of `Self` that \p fn's signature can refer to; the
/// scopes of the nominal type for instance members and initializers.
static ScopeParamNames getSelfTypeScopeParams(AbstractFunctionDecl *fn) {
  // TODO: Decide whether a static member can refer to its type's scope
  // parameters.
  if (fn->isStatic())
    return {};
  auto *nominal = fn->getDeclContext()->getSelfNominalTypeDecl();
  if (!nominal)
    return {};
  return getScopeParamNames(nominal);
}

ScopeBinder::ScopeBinder(AbstractFunctionDecl *fn, bool isSelfReferenced)
    : TheKind(Kind::Outer), Fn(fn), Repr(nullptr), Parent(nullptr),
      DeclBinder(nullptr), Depth(ScopeDepth::zero()) {
  ASSERT(fn->isInstanceMember() &&
         "only an instance member has an outer function type");
  bindScopeParams(/*declared=*/{});
  Accesses.push_back(isSelfReferenced
                         ? ScopeRef::forParam(ScopeDepth::zero(), Named.size())
                         : ScopeRef::forCallBody());
}

ScopeBinder::ScopeBinder(AbstractFunctionDecl *fn, const ScopeBinder *outer,
                         ArrayRef<ScopeRef> paramAccesses)
    : TheKind(Kind::Decl), Fn(fn), Repr(nullptr), Parent(outer),
      DeclBinder(this), Depth(ScopeDepth::zero()),
      Accesses(paramAccesses.begin(), paramAccesses.end()) {
  ASSERT(fn->isInstanceMember() == (outer != nullptr) &&
         "an instance member's own function type is nested in an outer one");
  ASSERT((paramAccesses.empty() ||
          paramAccesses.size() == fn->getParameters()->size()) &&
         "each parameter has an access, unless they aren't resolved yet");
  bindScopeParams(getWrittenScopeParams(fn));
}

void ScopeBinder::bindScopeParams(ScopeParamNames declared) {
  ASSERT(Named.empty() && "binds its scope parameters once");
  if (!Parent) {
    auto typeParams = getSelfTypeScopeParams(Fn);
    Named.append(typeParams.begin(), typeParams.end());
  }
  FirstDeclaredIndex = Named.size();
  Named.append(declared.begin(), declared.end());
}

FunctionScopeBinders::FunctionScopeBinders(AbstractFunctionDecl *fn)
    : FunctionScopeBinders(fn, evaluateOrFatal(fn->getASTContext().evaluator,
                                               ParamAccessScopesRequest{fn})) {}

// MSVC copies a ternary's result (a bug, probably?) and `ScopeBinder` isn't
// copyable, so we need this silly function to compile on windows. Boo.
static std::optional<ScopeBinder>
makeOuterBinder(AbstractFunctionDecl *fn, const ParamAccessScopes &accesses) {
  if (!fn->isInstanceMember())
    return std::nullopt;
  return std::optional<ScopeBinder>(std::in_place, fn,
                                    accesses.IsSelfReferenced);
}

FunctionScopeBinders::FunctionScopeBinders(AbstractFunctionDecl *fn,
                                           const ParamAccessScopes &accesses)
    : OuterBinder(makeOuterBinder(fn, accesses)),
      DeclBinder(fn, OuterBinder ? &*OuterBinder : nullptr, accesses.Params) {}

ScopeSignature ScopeBinder::getSignature() const {
  // Since scope parameters are contiguous indexes, 1 + the max index is
  // equivalent to the number of params. The first `Named.size()` params for
  // `Named` are always bound. Accesses may refer to them, or to a higher,
  // promoted index. To count scope params we compute:
  // max of `Named.size()`, 1 + max of Param Accesses at this binder depth
  // TODO: if we union-find accesses, does this remain correct?
  unsigned numScopeParams = Named.size();
  for (auto access : Accesses) {
    bool isOwnScopeParam = access.getKind() == ScopeRef::Kind::Param &&
                           access.getDepth() == ScopeDepth::zero();
    if (isOwnScopeParam)
      numScopeParams = std::max(numScopeParams, access.getIndex() + 1);
  }
  return ScopeSignature(numScopeParams);
}

bool ScopeBinder::namesFunctionTypeParam(Identifier name) const {
  for (auto *at = this; at->getKind() == Kind::Nested; at = at->Parent)
    if (llvm::any_of(at->Repr->getArgsTypeRepr()->getElements(),
                     [&](auto &elt) {
                       return elt.Name == name || elt.SecondName == name;
                     }))
      return true;
  return false;
}

std::optional<ScopeRef> ScopeBinder::lookUpScopeParam(ScopeName name) const {
  auto depth = ScopeDepth::zero();
  for (auto *at = this; at; at = at->Parent, depth = depth.deeper())
    if (auto index = findScopeParam(at->Named, name))
      return ScopeRef::forParam(depth, *index);
  return std::nullopt;
}

/// Get the scope of \p binder's parameter \p index's access, relative to a
/// function type \p depth inside it.
static ScopeRef lookUpAccess(const ScopeBinder &binder, unsigned index,
                             ScopeDepth depth) {
  auto accesses = binder.getAccesses();
  ASSERT(index < accesses.size() &&
         "the accesses of the parameters are resolved");
  ASSERT(accesses[index] != ScopeRef::forCallBody() &&
         "every access the signature refers to has a scope");
  return accesses[index].shifted(depth);
}

ScopeRef ScopeBinder::lookUpParamAccess(unsigned index) const {
  ASSERT(getKind() != Kind::Outer &&
         "types in the signature aren't resolved with the outer binder");
  return lookUpAccess(*DeclBinder, index, Depth);
}

ScopeRef ScopeBinder::lookUpSelfAccess() const {
  ASSERT(getKind() != Kind::Outer &&
         "types in the signature aren't resolved with the outer binder");
  ASSERT(DeclBinder->Parent && "only an instance member has `&self`");
  return lookUpAccess(*DeclBinder->Parent, /*index=*/0, Depth.deeper());
}

//===----------------------------------------------------------------------===//
// MARK: - Declared scope parameters
//===----------------------------------------------------------------------===//

/// Walk \p fnTy to find which of its scope parameters are referred to in its
/// parameter and result types. Binding the access of one of \p fnTy's params
/// isn't a use, but binding the access of a function type's param or
/// restricting a non-escapable type to one is.
static SmallBitVector getUsedScopeParams(AnyFunctionType *fnTy) {
  class UseFinder : public TypeWalker {
    SmallBitVector &Used;
    /// The number of function types entered within `fnTy`.
    ScopeDepth Depth = ScopeDepth::zero();

    void use(ScopeRef scope) {
      if (scope.getKind() != ScopeRef::Kind::Param || scope.getDepth() != Depth)
        return;
      ASSERT(scope.getIndex() < Used.size() &&
             "a scope in a signature refers to a scope parameter it binds");
      Used.set(scope.getIndex());
    }

  public:
    explicit UseFinder(SmallBitVector &used) : Used(used) {}

    Action walkToTypePre(Type ty) override {
      if (auto *nominal = dyn_cast<NominalType>(ty.getPointer()))
        for (auto scope : nominal->getScopeArgs())
          use(scope);
      if (auto *nested = dyn_cast<AnyFunctionType>(ty.getPointer())) {
        Depth = Depth.deeper();
        for (auto &param : nested->getParams())
          use(param.getAccessScope());
      }
      return Action::Continue;
    }

    Action walkToTypePost(Type ty) override {
      if (isa<AnyFunctionType>(ty.getPointer()))
        Depth = Depth.shallower();
      return Action::Continue;
    }
  };

  SmallBitVector used(fnTy->getScopeSignature().getNumParams());
  UseFinder finder(used);
  // Canonical types don't hide scopes behind sugar like type aliases.
  for (auto &param : fnTy->getParams())
    param.getPlainType()->getCanonicalType().walk(finder);
  fnTy->getResult()->getCanonicalType().walk(finder);
  return used;
}

/// Diagnose the scope parameters in \p declared that are declared repeatedly.
/// Returns the indexes of the repetitions.
static SmallBitVector diagnoseRedeclaredScopeParams(DiagnosticEngine &diags,
                                                    ScopeParamNames declared) {
  SmallBitVector redeclared(declared.size());
  for (auto [index, param] : llvm::enumerate(declared)) {
    auto earlier = declared.take_front(index);
    if (auto previous = findScopeParam(earlier, param.Item)) {
      auto name = param.Item.getIdentifier();
      diags.diagnose(param.Loc, diag::scope_param_redeclared, name);
      diags.diagnose(earlier[*previous].Loc, diag::invalid_redecl_prev_name,
                     name);
      redeclared.set(index);
    }
  }
  return redeclared;
}

void swift::checkDeclaredScopeParams(const ScopeBinder &binder, Type fnTy) {
  auto *fn = binder.getFunction();
  auto &diags = fn->getASTContext().Diags;
  auto declared = binder.getDeclared();
  auto diagnosed = diagnoseRedeclaredScopeParams(diags, declared);
  // A function type written in the signature can shadow any scope parameter.
  auto typeParams = binder.getKind() == ScopeBinder::Kind::Nested
                        ? ScopeParamNames()
                        : getSelfTypeScopeParams(fn);
  // Like with outer generic parameters, the shadowed one couldn't be named.
  for (auto [index, param] : llvm::enumerate(declared)) {
    if (auto shadowed = findScopeParam(typeParams, param.Item)) {
      auto name = param.Item.getIdentifier();
      diags.diagnose(param.Loc, diag::scope_param_shadows_outer, name);
      diags.diagnose(typeParams[*shadowed].Loc, diag::invalid_redecl_prev_name,
                     name);
      diagnosed.set(index);
    }
  }

  // Resolving a type that was diagnosed drops the scopes written in it.
  if (declared.empty() || canOmitScopes(fn) || fnTy->hasError())
    return;
  auto used = getUsedScopeParams(fnTy->castTo<AnyFunctionType>());
  // A redeclared or shadowing scope parameter is already diagnosed.
  for (auto [index, param] : llvm::enumerate(declared))
    if (!used[binder.getFirstDeclaredIndex() + index] && !diagnosed[index])
      diags.diagnose(param.Loc, diag::scope_param_unused,
                     param.Item.getIdentifier());
}

//===----------------------------------------------------------------------===//
// MARK: - Resolving written scopes
//===----------------------------------------------------------------------===//

/// Resolves \p repr, a scope written on a parameter or result of \p binder's
/// function type, returning an error scope if it doesn't resolve. Diagnoses
/// unknown scopes if they haven't already been diagnosed.
static ScopeRef resolveWrittenScope(const ScopeBinder &binder,
                                    ScopeRepr repr) {
  auto *fn = binder.getFunction();
  auto &ctx = fn->getASTContext();
  auto &diags = ctx.Diags;
  auto loc = repr.getLoc();

  switch (repr.getKind()) {
  case ScopeRepr::Kind::Immortal:
    return ScopeRef::forImmortal();

  case ScopeRepr::Kind::ScopeName: {
    auto name = repr.getScopeName().getIdentifier();
    if (binder.namesFunctionTypeParam(name)) {
      diags.diagnose(loc, diag::scoped_function_type_param);
      return ScopeRef::forError();
    }
    if (auto scope = binder.lookUpScopeParam(repr.getScopeName()))
      return *scope;
    // TODO: Support the scope of a parameter's type as a shorthand for a
    // scope parameter? We'd need to interpret it as an intersection to do this
    // correctly... or only accept when we can prove only one scope exists? Or
    // maybe containment + using the outer scopes is enough?
    if (findParam(fn, name))
      diags.diagnose(loc, diag::scoped_param_scope_unsupported, name);
    else
      diags.diagnose(loc, diag::scope_unknown, name);
    return ScopeRef::forError();
  }

  case ScopeRepr::Kind::Self:
    if (fn->hasImplicitSelfDecl())
      diags.diagnose(loc, diag::scoped_param_scope_unsupported, ctx.Id_self);
    else
      diags.diagnose(loc, diag::scoped_unknown_param, ctx.Id_self);
    return ScopeRef::forError();

  case ScopeRepr::Kind::AccessedValue: {
    auto name = repr.getAccessedValue();
    if (binder.namesFunctionTypeParam(name)) {
      diags.diagnose(loc, diag::scoped_function_type_param);
      return ScopeRef::forError();
    }
    auto index = findParam(fn, name);
    if (!index) {
      diags.diagnose(loc, diag::scoped_unknown_param, name);
      return ScopeRef::forError();
    }
    return binder.lookUpParamAccess(*index);
  }

  case ScopeRepr::Kind::AccessedSelf:
    ASSERT(fn->isInstanceMember() &&
           "`ParamAccessScopesRequest` invalidates a `&self` outside an "
           "instance member");
    return binder.lookUpSelfAccess();
  }
  llvm_unreachable("unhandled kind");
}

Type swift::applyScopedAttr(const ScopeBinder &binder, ScopedTypeAttr *attr,
                            Type ty) {
  auto &ctx = binder.getFunction()->getASTContext();
  auto &diags = ctx.Diags;
  if (ty->hasError())
    return ty;

  // FIXME: Diagnose scope restrictions on types without scope parameters,
  // such as escapable types and function types.
  auto *nominal = ty->getAs<NominalType>();
  if (!nominal)
    return ty;
  auto numParams = nominal->getDecl()->getScopeSignature().getNumParams();
  if (!numParams)
    return ty;

  if (nominal->hasScopeArgs()) {
    diags.diagnose(attr->getAttrLoc(), diag::scoped_applied_repeatedly);
    return ErrorType::get(ctx);
  }
  auto restrictions = attr->getRestrictions();
  for (auto restriction : restrictions) {
    if (auto label = restriction.getLabel()) {
      diags.diagnose(label->Loc, diag::scoped_labeled);
      return ErrorType::get(ctx);
    }
  }
  if (restrictions.size() != numParams) {
    bool tooMany = restrictions.size() > numParams;
    auto loc = tooMany ? restrictions[numParams].getScope().getLoc()
                       : attr->getAttrLoc();
    diags.diagnose(loc, diag::scoped_arg_count_mismatch, tooMany, ty,
                   restrictions.size(), numParams);
    return ErrorType::get(ctx);
  }

  SmallVector<ScopeRef, 2> scopes;
  for (auto restriction : restrictions)
    scopes.push_back(resolveWrittenScope(binder, restriction.getScope()));

  // FIXME [nested-errors]: The general rule in type resolution is that errors
  // in nested positions monadically propagate to make the entire type an
  // ErrorType rather than preserving the original error in its position.
  // It'd probably be better if we didn't do that (for one, we'd probably get
  // better diagnostics in invalid code), but for now, don't rock the boat.
  if (llvm::any_of(scopes, std::mem_fn(&ScopeRef::isError)))
    return ErrorType::get(ctx);

  return NominalType::get(nominal->getDecl(), nominal->getParent(),
                          nominal->getGenericArgs(), ctx, scopes);
}

//===----------------------------------------------------------------------===//
// MARK: - Binding the accesses of parameters
//===----------------------------------------------------------------------===//

/// Resolve the scope \p binding binds its access to, relative to \p binder.
/// Returns an error scope if it doesn't resolve or was already diagnosed,
/// and diagnoses it if it wasn't.
static ScopeRef resolveBinding(const ScopeBinder &binder,
                               AccessScopeTypeAttr *binding) {
  if (binding->isInvalid())
    return ScopeRef::forError();
  auto scope = binding->getScope();
  ASSERT(scope.getKind() != ScopeRepr::Kind::Immortal &&
         "a binding to 'immortal' is invalid");
  ASSERT((binder.getKind() == ScopeBinder::Kind::Nested ||
          !findAccessedParam(binder.getFunction(), scope)) &&
         "a binding to another parameter's access is invalid");
  auto resolved = resolveWrittenScope(binder, scope);
  if (resolved.isError())
    binding->setInvalid();
  return resolved;
}

ScopeRef swift::resolveAccessBinding(const ScopeBinder &binder,
                                     TypeRepr *repr,
                                     ParameterTypeFlags flags) {
  auto &diags = binder.getFunction()->getASTContext().Diags;
  auto *binding = getAccessBinding(diags, repr);
  if (!binding)
    return ScopeRef::forCallBody();
  auto scope = resolveBinding(binder, binding);
  if (!scope.isError() &&
      flags.getValueOwnership() == ValueOwnership::Owned) {
    diags.diagnose(binding->getAttrLoc(), diag::scoped_consuming_param);
    binding->setInvalid();
    scope = ScopeRef::forError();
  }
  return scope;
}

ParamAccessScopes
ParamAccessScopesRequest::evaluate(Evaluator &evaluator,
                                   AbstractFunctionDecl *fn) const {
  ASSERT(resolvesScopesInSignature(fn));
  auto reprs = getSignatureReprs(fn);
  auto *params = fn->getParameters();
  SmallVector<bool> isReferenced(params->size());
  bool isSelfReferenced = false;
  auto &ctx = fn->getASTContext();
  auto &diags = ctx.Diags;
  for (auto *attr : getScopeAttrs(reprs)) {
    for (auto scope : getWrittenScopes(attr)) {
      if (scope.getKind() == ScopeRepr::Kind::AccessedSelf) {
        if (fn->isInstanceMember()) {
          isSelfReferenced = true;
        } else if (!attr->isInvalid()) {
          if (fn->hasImplicitSelfDecl())
            diags.diagnose(scope.getLoc(), diag::scoped_self_no_access);
          else
            diags.diagnose(scope.getLoc(), diag::scoped_unknown_param,
                           ctx.Id_self);
          attr->setInvalid();
        }
      } else if (auto index = findAccessedParam(fn, scope)) {
        isReferenced[*index] = true;
      }
    }
  }

  ParamAccessScopes accesses;
  accesses.IsSelfReferenced = isSelfReferenced;

  // Determine which parameters' access scopes are referenced and need to be
  // promoted to scope parameters on the function, by reserving an index. Empty
  // accesses are fine because binding an access to another parameter's access
  // is rejected (for now).
  FunctionScopeBinders binders(fn, accesses);
  auto &binder = binders.getDeclBinder();
  unsigned next = binder.getNamed().size();
  SmallVector<ScopeRef> paramAccesses;
  for (auto [param, referenced] : llvm::zip_equal(*params, isReferenced)) {
    auto *repr = param->getTypeRepr();
    auto *binding = repr ? getAccessBinding(diags, repr) : nullptr;
    if (binding && findAccessedParam(fn, binding->getScope())) {
      // Diagnose cases like func foo(a: &b, b).
      // TODO: Union-find over accesses to promote the canonical parameter's
      // access and have other accesses reference it.
      diags.diagnose(binding->getScope().getLoc(),
                     diag::access_scope_bound_to_param_unsupported);
      binding->setInvalid();
    }
    if (binding)
      paramAccesses.push_back(resolveBinding(binder, binding));
    else if (referenced)
      paramAccesses.push_back(ScopeRef::forParam(ScopeDepth::zero(), next++));
    else
      paramAccesses.push_back(ScopeRef::forCallBody());
  }
  accesses.Params = ctx.AllocateCopy(paramAccesses);
  return accesses;
}

//===----------------------------------------------------------------------===//
// MARK: - Scope saturation
//===----------------------------------------------------------------------===//

/// Whether \p ty, a type in \p fn's signature, is missing scopes \p fn must
/// write. Returns false if \p ty contains an error.
static bool isMissingScopes(AbstractFunctionDecl *fn, Type ty) {
  return !ty->hasError() && !canOmitScopes(fn) && hasScopeUnsaturatedType(ty);
}

Type swift::checkScopeSaturated(AbstractFunctionDecl *fn, TypeRepr *repr,
                                Type ty) {
  if (!isMissingScopes(fn, ty))
    return ty;
  auto &ctx = fn->getASTContext();
  auto &diags = ctx.Diags;
  auto *base = lookThroughAllWrappers(repr);
  // A scope can only be written on a type named directly as a parameter or
  // result, so only there was one left out. Elsewhere, like in an optional or
  // a tuple, the type isn't supported.
  auto *nominal = ty->getInOutObjectType()->getAs<NominalType>();
  if (nominal && isa<DeclRefTypeRepr>(base) && !nominal->hasScopeArgs())
    diags.diagnose(base->getStartLoc(), diag::scoped_elided);
  else
    diags.diagnose(repr->getStartLoc(),
                   diag::scoped_nonescapable_in_param_position);
  return ErrorType::get(ctx);
}

Type swift::checkOpaqueResultScopes(FuncDecl *fn, TypeRepr *repr, Type ty) {
  // TODO: Support scopes in opaque result types, which aren't resolved with
  // them.
  if (!isMissingScopes(fn, ty))
    return ty;
  auto &ctx = fn->getASTContext();
  ctx.Diags.diagnose(repr->getStartLoc(),
                     diag::scoped_nonescapable_in_param_position);
  return ErrorType::get(ctx);
}

/// Whether the types \p params and \p result of \p fn, whose signature
/// resolves scopes, are saturated with scopes where they must be, or were
/// diagnosed.
static bool areScopesSaturated(AbstractFunctionDecl *fn,
                               ArrayRef<AnyFunctionType::Param> params,
                               Type result) {
  for (auto [param, paramDecl] : llvm::zip_equal(params, *fn->getParameters()))
    if (paramDecl->getTypeRepr() && isMissingScopes(fn, param.getPlainType()))
      return false;
  auto *func = dyn_cast<FuncDecl>(fn);
  return !func || !func->getResultTypeRepr() || !isMissingScopes(fn, result);
}

//===----------------------------------------------------------------------===//
// MARK: - The function's type
//===----------------------------------------------------------------------===//

void swift::addScopes(AbstractFunctionDecl *fn,
                      AnyFunctionType::ExtInfoBuilder &info,
                      MutableArrayRef<AnyFunctionType::Param> params,
                      Type &result) {
  if (!resolvesScopesInSignature(fn))
    return;
  CONDITIONAL_ASSERT(areScopesSaturated(fn, params, result) &&
                     "a scope-unsaturated type escaped");
  FunctionScopeBinders binders(fn);
  auto &binder = binders.getDeclBinder();
  // FIXME: A consumed parameter has no access, which checking the declaration
  // diagnoses, but a referenced one is still promoted. The scope parameter is
  // then unconstrained. `ParamAccessScopesRequest` should resolve the access to
  // an error scope instead.
  for (auto [param, paramDecl, access] :
       llvm::zip_equal(params, *fn->getParameters(), binder.getAccesses()))
    param = param.withAccessScope(hasAccess(paramDecl)
                                      ? access
                                      : ScopeRef::forCallBody());
  info = info.withScopeSignature(binder.getSignature());

  if (isa<ConstructorDecl>(fn))
    result = getScopedSelfType(fn, result);
}

Type swift::getScopedSelfType(AbstractFunctionDecl *fn, Type selfTy) {
  if (!resolvesScopesInSignature(fn))
    return selfTy;
  // FIXME: A failable initializer's result is an optional, whose generic
  // argument can't have scopes, so neither does its `self`.
  if (auto *ctor = dyn_cast<ConstructorDecl>(fn))
    if (ctor->isFailable())
      return selfTy;
  auto numParams = getSelfTypeScopeParams(fn).size();
  if (!numParams)
    return selfTy;
  auto *declared = selfTy->castTo<NominalType>();
  ASSERT(declared->isEqual(fn->getDeclContext()->getDeclaredInterfaceType()) &&
         "`self` has its type's declared type");
  SmallVector<ScopeRef, 2> scopes;
  for (unsigned index : range(numParams))
    scopes.push_back(ScopeRef::forParam(ScopeDepth::zero(), index));
  return NominalType::get(declared->getDecl(), declared->getParent(),
                          declared->getGenericArgs(), fn->getASTContext(),
                          scopes);
}

void swift::addSelfScopes(AbstractFunctionDecl *fn,
                          AnyFunctionType::ExtInfoBuilder &info,
                          AnyFunctionType::Param &self) {
  if (!resolvesScopesInSignature(fn) || !fn->isInstanceMember())
    return;
  FunctionScopeBinders binders(fn);
  auto &outer = binders.getOuterBinder();
  self = self.withType(getScopedSelfType(fn, self.getPlainType()));
  // FIXME: Like a consumed parameter, a consumed `self` that's referenced still
  // binds `&self`'s scope parameter, which is then unconstrained.
  info = info.withScopeSignature(outer.getSignature());
  if (hasAccess(fn->getImplicitSelfDecl()))
    self = self.withAccessScope(outer.getAccesses().front());
}

//===----------------------------------------------------------------------===//
// MARK: - Checking signatures
//===----------------------------------------------------------------------===//

/// Diagnoses \p loc, a scope in \p fn's signature that refers to or binds the
/// access of \p param, if it's consumed, so that it has no access.
static void checkAccess(AbstractFunctionDecl *fn, ParamDecl *param,
                        SourceLoc loc) {
  if (hasAccess(param))
    return;
  auto &ctx = fn->getASTContext();
  auto &diags = ctx.Diags;
  diags.diagnose(loc, diag::scoped_consuming_param);
  if (param->isSelfParameter()) {
    diags.diagnose(fn->getLoc(), diag::scoped_consuming_param_here,
                   ctx.Id_self);
  } else if (param->getValueOwnership() != ValueOwnership::Default) {
    diags.diagnose(param->getLoc(), diag::scoped_consuming_param_here,
                   param->getParameterName());
  } else {
    ASSERT(isa<ConstructorDecl>(fn) &&
           "only initializers consume parameters by default");
    diags.diagnose(param->getLoc(),
                   diag::scoped_init_param_consuming_by_default);
  }
}

void swift::checkScopedSignature(AbstractFunctionDecl *fn) {
  if (!resolvesScopesInSignature(fn))
    return;
  auto &ctx = fn->getASTContext();
  auto *params = fn->getParameters();
  // Resolving the accesses diagnoses and invalidates the scopes that can't
  // refer to an access, like `&self` in a static function.
  auto accesses = evaluateOrFatal(ctx.evaluator, ParamAccessScopesRequest{fn});
  auto ownTy = fn->hasImplicitSelfDecl() ? fn->getMethodInterfaceType()
                                         : fn->getInterfaceType();
  FunctionScopeBinders binders(fn, accesses);
  checkDeclaredScopeParams(binders.getDeclBinder(), ownTy);

  auto reprs = getSignatureReprs(fn);

  for (auto *attr : getScopeAttrs(reprs)) {
    if (attr->isInvalid())
      continue;
    for (auto scope : getWrittenScopes(attr)) {
      if (auto index = findAccessedParam(fn, scope)) {
        checkAccess(fn, params->get(*index), scope.getLoc());
      } else if (scope.getKind() == ScopeRepr::Kind::AccessedSelf) {
        ASSERT(fn->isInstanceMember() &&
               "`ParamAccessScopesRequest` invalidates a `&self` outside an "
               "instance member");
        checkAccess(fn, fn->getImplicitSelfDecl(), scope.getLoc());
      }
    }
  }

  for (auto [param, access] : llvm::zip_equal(*params, accesses.Params)) {
    // If the access is an error, we've already diagnosed it.
    if (access.isError()) continue;

    if (auto *repr = param->getTypeRepr())
      if (auto *binding = getAccessBinding(ctx.Diags, repr))
        checkAccess(fn, param, binding->getAttrLoc());
  }
}

//===----------------------------------------------------------------------===//
// MARK: - Nominal types
//===----------------------------------------------------------------------===//

ScopeSignature
NominalScopeSignatureRequest::evaluate(Evaluator &evaluator,
                                       NominalTypeDecl *decl) const {
  if (!scopeRestrictionsEnabled(decl))
    return ScopeSignature();
  if (!isa<StructDecl>(decl) && !isa<EnumDecl>(decl))
    return ScopeSignature();
  auto *attr = decl->getAttrs().getAttribute<ScopeParamsAttr>();
  auto &diags = decl->getASTContext().Diags;
  // FIXME: Support scope parameters on generic types. Code that rebuilds a
  // nominal type with new generic arguments drops its scopes (e.g.
  // `stripConcurrency`, `TypeOfReference`, `SILTypeSubstitution`).
  if (decl->isGenericContext()) {
    if (attr) {
      diags.diagnose(attr->getLocation(), diag::scope_params_generic_context);
      attr->setInvalid();
    }
    return ScopeSignature();
  }
  // TODO: Make a type with scope parameters non-escapable.
  if (decl->canBeEscapable() != TypeDecl::CanBeInvertible::Never) {
    if (attr) {
      diags.diagnose(attr->getLocation(), diag::scope_params_escapable_type);
      attr->setInvalid();
    }
    return ScopeSignature();
  }
  // TODO: Give an undeclared non-escapable type an implicit scope parameter
  // when translating another module or migrating.
  if (!attr) {
    diags.diagnose(decl->getLoc(), diag::scope_params_required,
                   decl->getName());
    return ScopeSignature();
  }
  auto declared = attr->getParamList()->getParams();
  diagnoseRedeclaredScopeParams(diags, declared);
  return ScopeSignature(declared.size());
}

//===----------------------------------------------------------------------===//
// MARK: - Storage
//===----------------------------------------------------------------------===//

void swift::checkStorageScopes(AbstractStorageDecl *storage) {
  // TODO: Support accessors.
  // FIXME: Stored properties are allowed, but their accessors have neither
  // scopes nor lifetime dependencies.
  // FIXME: Diagnose a scope-unsaturated function type in a stored property.
  if (!scopeRestrictionsEnabled(storage->getDeclContext()) ||
      storage->hasStorage())
    return;
  auto ty = storage->getValueInterfaceType();
  if (ty->hasError() || !hasScopeUnsaturatedType(ty))
    return;
  auto *repr = storage->getResultTypeRepr();
  storage->getASTContext().Diags.diagnose(
      repr ? repr->getStartLoc() : storage->getLoc(),
      diag::scoped_nonescapable_in_storage, isa<SubscriptDecl>(storage));
}
