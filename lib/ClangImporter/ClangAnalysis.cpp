#include "ClangDerivedConformances.h"
#include "CxxUnsafetyReason.h"
#include "ImporterImpl.h"
#include "SwiftDeclSynthesizer.h"
#include "swift/AST/ArgumentList.h"
#include "swift/AST/ASTWalker.h"
#include "swift/AST/Attr.h"
#include "swift/AST/DiagnosticsClangImporter.h"
#include "swift/AST/Expr.h"
#include "swift/AST/Initializer.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/Pattern.h"
#include "swift/AST/TypeWalker.h"
#include "swift/AST/Types.h"
#include "swift/Basic/Defer.h"
#include "swift/Basic/Statistic.h"
#include "swift/ClangImporter/ClangImporter.h"
#include "swift/ClangImporter/ClangImporterRequests.h"
#include "clang/AST/Attr.h"
#include "clang/AST/CXXInheritance.h"
#include "clang/AST/DeclCXX.h"
#include "clang/AST/DeclObjC.h"
#include "clang/AST/Expr.h"
#include "clang/AST/ExprCXX.h"
#include "clang/AST/RecordLayout.h"
#include "clang/AST/Type.h"
#include "clang/Basic/Specifiers.h"
#include "clang/Sema/Sema.h"
#include "llvm/ADT/DenseSet.h"
#include "llvm/ADT/SmallPtrSet.h"
#include "llvm/ADT/SmallVector.h"
#include <algorithm>

using namespace swift;
using namespace importer;

bool importer::hasImportReferenceAttr(const clang::RecordDecl *decl) {
  return hasSwiftAttribute(decl, {"import_reference"});
}

const clang::Decl *importer::getSwiftAttrSource(const clang::Decl *decl) {
  // An explicit specialization has its own attributes, and an instantiated one
  // has those of its pattern.
  auto *spec = dyn_cast<clang::ClassTemplateSpecializationDecl>(decl);
  if (!spec || spec->getSpecializationKind() != clang::TSK_Undeclared ||
      spec->hasDefinition())
    return decl;

  auto *tmpl = spec->getSpecializedTemplate();
  llvm::SmallVector<clang::ClassTemplatePartialSpecializationDecl *, 1>
      partialSpecs;
  tmpl->getPartialSpecializations(partialSpecs);
  if (!partialSpecs.empty())
    return decl;

  // A member template of a class template specialization is instantiated
  // without its swift_attrs, so find the template it was instantiated from, as
  // Sema does when picking the pattern.
  while (!tmpl->isMemberSpecialization()) {
    auto *from = tmpl->getInstantiatedFromMemberTemplate();
    if (!from)
      break;
    tmpl = from;
  }

  // Attributes propagate to later redeclarations only, and the template seen
  // when the specialization was named may be an earlier one.
  auto *pattern = tmpl->getTemplatedDecl();
  if (auto *definition = pattern->getDefinition())
    return definition;
  return pattern->getMostRecentDecl();
}

bool importer::hasSwiftAttributeOnAnyRedecl(const clang::RecordDecl *decl,
                                            ArrayRef<StringRef> attrs) {
  return llvm::any_of(getSwiftAttrSource(decl)->redecls(),
                      [&](const clang::Decl *redecl) {
                        return hasSwiftAttribute(redecl, attrs);
                      });
}

bool importer::isForeignReferenceRecord(const clang::RecordDecl *decl,
                                        Evaluator &eval) {
  // Only ask the request once there is a definition. It is cached per
  // declaration, so asking about a class template specialization that has not
  // been instantiated yet would cache "not a reference" for good, even though
  // instantiating it may reveal a reference base.
  if (decl->getDefinition())
    return evaluateOrDefault(eval, ForeignReferenceTypeInfoRequest({decl}),
                             ForeignReferenceTypeInfo())
        .isReference();

  // Without one, a direct annotation is all there is to go on.
  return hasSwiftAttributeOnAnyRedecl(decl, {"import_reference"});
}

bool importer::hasImportAsOpaquePointerAttr(const clang::RecordDecl *decl) {
  return hasSwiftAttribute(decl, {"import_opaque_pointer"});
}

//===----------------------------------------------------------------------===//
// Direct view analysis
//===----------------------------------------------------------------------===//

namespace {

/// Whether \p type is "self-contained" for the purpose of direct-view
/// inference: it is escapable (SWIFT_SELF_CONTAINED or inferred), a foreign
/// reference type (SWIFT_SHARED_REFERENCE / SWIFT_IMMORTAL_REFERENCE), or a
/// record with the import_owned attribute (SWIFT_SELF_CONTAINED or API notes).
/// A record explicitly marked unsafe is never self-contained, which also
/// excludes SWIFT_UNSAFE_REFERENCE.
bool isSelfContainedForDirectView(const clang::Type *type, Evaluator &eval) {
  type = type->getUnqualifiedDesugaredType();

  // A function (pointer) refers to code, and a pointer to member is an offset
  // rather than an address, so neither can dangle.
  if (type->isFunctionPointerType() || type->isFunctionType() ||
      type->isMemberPointerType())
    return true;

  if (const auto *recordType = type->getAs<clang::RecordType>()) {
    auto *recordDecl = recordType->getDecl();
    auto *definition = recordDecl->getDefinition();
    // An explicitly unsafe type is never self-contained, so its unsafety is
    // not silently dropped by an enclosing view. The annotation may sit on any
    // declaration of the type, so consider the whole chain.
    if (importer::hasSwiftAttributeOnAnyRedecl(recordDecl, {"unsafe"}))
      return false;
    // Reference types are managed by Swift, so a pointer to one does not
    // introduce a lifetime dependency. This holds for a reference type that has
    // only been declared, too.
    if (importer::isForeignReferenceRecord(recordDecl, eval))
      return true;
    if (!definition)
      return false;
    if (importer::hasOwnedValueAttr(definition))
      return true;
  }

  return evaluateOrDefault(eval, ClangTypeEscapability({type, nullptr}),
                           CxxEscapability::Unknown) ==
         CxxEscapability::Escapable;
}

bool isDirectViewTypeImpl(const clang::Type *type, Evaluator &eval,
                          llvm::SmallDenseSet<const clang::Decl *, 4> &seen) {
  type = type->getUnqualifiedDesugaredType();

  // (A) A pointer or reference is a direct view if its pointee is
  // self-contained. Block and ObjC-object pointers are not "pointers into a
  // buffer of self-contained objects", so they are deliberately not matched
  // here.
  if (type->isPointerType() || type->isReferenceType()) {
    clang::QualType pointee = type->getPointeeType();
    // We do not know what is stored at the pointed-to memory, so a `void *`
    // cannot be a pointer into a buffer of self-contained objects.
    if (pointee->isFunctionType() || pointee->isVoidType())
      return false;
    return isSelfContainedForDirectView(pointee.getTypePtr(), eval);
  }

  // (B) A record is a direct view if every field and base is either
  // self-contained or itself a direct view. A record with no indirection at
  // all is treated as having a single level of indirection, so that a
  // non-escapable marker type (`struct SWIFT_VIEW Token { long id; };`)
  // stays a direct view: it holds no pointer, so nothing in it can dangle.
  if (const auto *recordType = type->getAs<clang::RecordType>()) {
    auto *recordDecl = recordType->getDecl()->getDefinition();
    if (!recordDecl)
      return false;
    if (importer::hasSwiftAttribute(recordDecl, {"unsafe"}))
      return false;
    if (!seen.insert(recordDecl).second)
      return true;

    // A base or field that is neither self-contained nor itself a direct view
    // can dangle, which disqualifies the enclosing record.
    auto canDangle = [&](clang::QualType t) {
      const clang::Type *ty = t.getTypePtr();
      return !isSelfContainedForDirectView(ty, eval) &&
             !isDirectViewTypeImpl(ty, eval, seen);
    };

    return !anySubobjectTypeSatisfies(recordDecl, canDangle);
  }

  // (C) Anything else is not itself a direct view.
  return false;
}

} // end anonymous namespace

bool importer::isDirectViewType(const clang::Type *type, Evaluator &eval) {
  llvm::SmallDenseSet<const clang::Decl *, 4> seen;
  return isDirectViewTypeImpl(type, eval, seen);
}

bool importer::isDirectViewType(const clang::Decl *decl, ASTContext &swiftCtx) {
  if (const auto *typeDecl = dyn_cast<clang::TypeDecl>(decl)) {
    clang::QualType type = typeDecl->getASTContext().getTypeDeclType(typeDecl);
    return isDirectViewType(type.getTypePtr(), swiftCtx.evaluator);
  }
  return false;
}

namespace {
/// The retain:/release: attributes written on any declaration of a record.
struct RetainReleaseInfo {
  RetainReleaseInfo(const clang::RecordDecl *decl) : decl(decl) {
    // The annotation can sit on any declaration of the record, so gather from
    // the whole chain. Key on the attribute string, so that a copy inherited by
    // a later redeclaration is not counted as a second annotation.
    llvm::SmallDenseSet<StringRef, 2> seen;
    for (auto *redecl : getSwiftAttrSource(decl)->redecls()) {
      for (auto *attr : redecl->specific_attrs<clang::SwiftAttrAttr>()) {
        StringRef attrStr = attr->getAttribute();
        StringRef name = attrStr;
        if (name.consume_front("retain:")) {
          if (seen.insert(attrStr).second) {
            retainAttrs.push_back(attr);
            retainName = name;
          }
        } else if (name.consume_front("release:")) {
          if (seen.insert(attrStr).second) {
            releaseAttrs.push_back(attr);
            releaseName = name;
          }
        }
      }
    }
  }

  /// The name of the last retain: operation (empty if none).
  StringRef getRetain() const { return retainName; }

  /// The name of the last release: operation (empty if none).
  StringRef getRelease() const { return releaseName; }

  bool isImmortal() const {
    return isValid() && retainName == "immortal" && releaseName == "immortal";
  }

  bool hasMixedImmortality() const {
    bool retainImmortal = retainName == "immortal";
    bool releaseImmortal = releaseName == "immortal";
    return retainImmortal != releaseImmortal;
  }

  bool isValid() const {
    return retainAttrs.size() == 1 && releaseAttrs.size() == 1 &&
           !hasMixedImmortality();
  }

  /// Emit "retain and release functions specified on / inherited from" note.
  void
  noteRetainReleaseOrigin(ClangImporter::Implementation &Impl,
                          clang::SourceLocation loc,
                          std::optional<bool> isRelease = std::nullopt) const {
    if (loc.isValid()) {
      unsigned sel = 2 /* retain and release functions */;
      if (isRelease.has_value())
        sel = isRelease.value() ? 1 /* release function */
                                : 0 /* retain function */;
      Impl.diagnose(HeaderLoc(loc), diag::retain_release_function_origin, sel,
                    /*isInherited=*/false, decl);
    }
    // Otherwise: no usable attribute location and not inherited -> omit.
  }

  /// Diagnose malformed retain:/release: attributes via \p Impl (if non-null).
  /// Returns whether the annotations are structurally well-formed.
  bool checkShape(ClangImporter::Implementation *Impl) const {
    HeaderLoc loc(decl->getLocation());
    auto checkOp = [&](bool isRelease) {
      auto &attrs = isRelease ? releaseAttrs : retainAttrs;
      auto &name = isRelease ? releaseName : retainName;
      if (attrs.size() != 1) {
        if (Impl) {
          Impl->diagnose(loc,
                         diag::reference_type_exactly_one_retain_release_attr,
                         isRelease, decl);
          for (auto *attr : attrs)
            noteRetainReleaseOrigin(*Impl, attr->getLocation(), isRelease);
        }
        return false;
      }
      if (name.empty()) {
        if (Impl) {
          Impl->diagnose(loc, diag::reference_type_empty_retain_release_name,
                         isRelease, decl);
          noteRetainReleaseOrigin(*Impl, attrs[0]->getLocation(), isRelease);
        }
        return false;
      }
      return true;
    };
    bool retainOk = checkOp(/*isRelease=*/false);
    bool releaseOk = checkOp(/*isRelease=*/true);
    if (!retainOk || !releaseOk)
      return false;

    if (hasMixedImmortality()) {
      if (Impl) {
        Impl->diagnose(loc, diag::reference_type_mixed_immortal_marker, decl);
        noteRetainReleaseOrigin(*Impl, retainAttrs[0]->getLocation());
      }
      return false;
    }
    return true;
  }

private:
  const clang::RecordDecl *decl;
  StringRef retainName, releaseName;
  llvm::SmallVector<const clang::SwiftAttrAttr *, 1> retainAttrs, releaseAttrs;
};

class ForeignReferenceTypeChecker {
  /// We are checking this to determine whether it is a foreign reference type.
  const clang::CXXRecordDecl *checkedDecl;

  /// Used for emitting diagnostics.
  ClangImporter::Implementation *Impl = nullptr;

  /// Whether we encountered a non-record base during the base traversal.
  bool hasNonRecordBase = false;

  /// Base classes that are marked as FRTs. Populated by \c visitBases().
  llvm::SmallVector<const clang::CXXRecordDecl *, 1> FRTBases;

  /// Virtual bases, which we only need to visit once.
  llvm::SmallPtrSet<const clang::CXXRecordDecl *, 1> virtualBases;

  /// Recursively visits the bases of \p decl to accumulate FRT information.
  ///
  /// If exactly one base of \p decl leads to an annotated FRT base class, then
  /// this function returns a pointer to that direct base. Returns \c nullptr
  /// otherwise.
  const clang::CXXRecordDecl *visitBases(const clang::CXXRecordDecl *decl) {
    if (!decl->hasDefinition())
      // Without a definition, there's no inheritance info to check.
      return nullptr;

    const clang::CXXRecordDecl *singleFRTSuperclass = nullptr;
    bool multipleFRTSuperclasses = false;
    for (auto declBase : decl->bases()) {
      auto *base = declBase.getType()->getAsCXXRecordDecl();
      if (!base) {
        // It is possible to encounter `clang::TemplateSpecializationType`s.
        // In such cases, report this as invalid and continue past it.
        hasNonRecordBase = true;
        continue;
      }

      ASSERT(base->hasDefinition() && "base record should be complete");
      base = base->getDefinition();
      ASSERT(!base->isDependentContext() && "base should not be dependent");

      if (!declBase.isVirtual() || virtualBases.insert(base).second) {
        bool baseIsFRT;
        if (importer::hasImportReferenceAttr(base)) {
          FRTBases.push_back(base);
          baseIsFRT = true;
        } else {
          baseIsFRT = static_cast<bool>(visitBases(base));
        }

        if (baseIsFRT && !declBase.isVirtual() &&
            declBase.getAccessSpecifier() ==
                clang::AccessSpecifier::AS_public) {
          if (singleFRTSuperclass)
            multipleFRTSuperclasses = true;
          else
            singleFRTSuperclass = base;
        }
      }
    }

    return multipleFRTSuperclasses ? nullptr : singleFRTSuperclass;
  }

  /// Whether \p base is non-null and has an offset of zero from \c checkedDecl.
  bool isPresentAndAtOffsetZero(const clang::CXXRecordDecl *base) const {
    ASSERT(checkedDecl);
    if (checkedDecl->isInvalidDecl())
      return false;
    if (base == nullptr)
      return false;
    auto &clangCtx = checkedDecl->getASTContext();
    auto &layout = clangCtx.getASTRecordLayout(checkedDecl);
    return layout.getBaseClassOffset(base).isZero();
  }

public:
  ForeignReferenceTypeChecker(const clang::CXXRecordDecl *checkedDecl)
      : checkedDecl{checkedDecl} {}

  ForeignReferenceTypeChecker &&
  withDiagnostics(ClangImporter::Implementation &ImplRef) && {
    Impl = &ImplRef;
    return std::move(*this);
  }

  ForeignReferenceTypeInfo check() && {
    ASSERT(checkedDecl && "ForeignReferenceTypeInfo should only be used once");
    SWIFT_DEFER { checkedDecl = nullptr; };

    if (importer::hasImportReferenceAttr(checkedDecl)) {
      // checkedDecl is explicitly annotated as a foreign reference type.
      // Do not let it have a primarySuperclass, to prevent upcasting past the
      // annotation boundary in the class hierarchy.
      auto rrInfo = RetainReleaseInfo(checkedDecl);
      if (rrInfo.isImmortal())
        return ForeignReferenceTypeInfo::Immortal(checkedDecl,
                                                  /*primarySuperclass=*/nullptr,
                                                  /*isValid=*/rrInfo.isValid());
      else
        return ForeignReferenceTypeInfo::Shared(
            checkedDecl, /*primarySuperclass=*/nullptr,
            /*isLibkernObject=*/
            importer::hasSwiftAttributeOnAnyRedecl(
                checkedDecl, {"libkern_ownership_convention"}),
            /*isValid=*/rrInfo.isValid());
    }

    const clang::CXXRecordDecl *uniqueDirectFRTBase = visitBases(checkedDecl);
    if (FRTBases.empty()) {
      // Neither checkedDecl nor any of its base classes are annotated as
      // a reference type, so checkedDecl is a value type.
      ASSERT(uniqueDirectFRTBase == nullptr &&
             "there should be no superclass if there are no FRT bases");
      return ForeignReferenceTypeInfo::Value();
    }

    // The primary FRT superclass is the unique direct FRT base of checkedDecl,
    // but only if it is at offset 0 (so a pointer bitcast suffices for upcast).
    auto *primarySuperclass = isPresentAndAtOffsetZero(uniqueDirectFRTBase)
                                  ? uniqueDirectFRTBase
                                  : nullptr;

    const clang::CXXRecordDecl *FRTBase = nullptr;
    bool seenShared = false, seenMultipleShared = false, seenImmortal = false,
         seenInvalidOps = false;

    for (auto *base : FRTBases) {
      auto rrInfo = RetainReleaseInfo(base);
      seenInvalidOps |= !rrInfo.isValid();
      if (rrInfo.isImmortal()) {
        seenImmortal = true;
      } else {
        if (!FRTBase) {
          FRTBase = base;
          seenShared = true;
        } else {
          seenMultipleShared = true;
        }
      }
    }

    // If there are no shared references, FRTBase is the first immortal base.
    if (!FRTBase) {
      ASSERT(seenImmortal && "should have encountered immortal FRTBase");
      FRTBase = FRTBases.front();
    }

    if (seenMultipleShared || (seenShared && seenImmortal) || seenInvalidOps) {
      // checkedDecl is an invalid FRT, either because it has multiple shared
      // FRT bases (ambiguous retain/release ops), or because it has mixed
      // ancestry between shared and immortal bases.
      if (Impl)
        Impl->diagnose(HeaderLoc{checkedDecl->getLocation()},
                       diag::cant_infer_frt_in_cxx_inheritance, checkedDecl);

      // decl inherits from FRT base, so we should treat it as a reference
      // type, albeit an invalid one (due to ambiguity).
      //
      // return ForeignReferenceTypeInfo::Shared(FRTBase, nullptr,
      //                                         isLibkernObject(FRTBase),
      //                                         /*isValid=*/false);
      //
      // However, to honor the existing behavior, (for now) we will report
      // that this is an (invalid) value type.
      return ForeignReferenceTypeInfo::Value(/*isValid=*/false);
    }

    if (seenImmortal)
      return ForeignReferenceTypeInfo::Immortal(FRTBase, primarySuperclass);

    return ForeignReferenceTypeInfo::Shared(
        FRTBase, primarySuperclass,
        importer::hasSwiftAttributeOnAnyRedecl(
            FRTBase, {"libkern_ownership_convention"}));
  }
};
} // namespace

void swift::simple_display(llvm::raw_ostream &out,
                           const ForeignReferenceTypeInfoDescriptor &desc) {
  out << "Checking foreign reference type info for '";
  printRecordName(out, desc.decl);
  out << "'\n";
}

SourceLoc
swift::extractNearestSourceLoc(const ForeignReferenceTypeInfoDescriptor &desc) {
  return SourceLoc();
}

ForeignReferenceTypeInfo
importer::getUncachedForeignReferenceTypeInfo(const clang::RecordDecl *decl) {
  // The annotation can sit on any declaration of the record: within a
  // translation unit a swift_attr is inherited by later redeclarations only,
  // and a chain assembled across modules is not merged at all. Answer for the
  // declaration that carries the information: the definition when there is one,
  // since reference-ness can also be inherited from a base class, and otherwise
  // the declaration spelling the annotation. Clients can then use the request
  // without walking the chain themselves.
  if (auto *definition = decl->getDefinition()) {
    decl = definition;
  } else if (!importer::hasImportReferenceAttr(decl)) {
    for (auto *redecl : decl->redecls()) {
      auto *record = cast<clang::RecordDecl>(redecl);
      if (importer::hasImportReferenceAttr(record)) {
        decl = record;
        break;
      }
    }
  }
  if (auto *cxxDecl = dyn_cast<clang::CXXRecordDecl>(decl))
    return ForeignReferenceTypeChecker(cxxDecl).check();

  // If this isn't a C++ record, then there's no inheritance (nor any of the
  // associated complications) to worry about. Just look for ref attributes.

  if (importer::hasImportReferenceAttr(decl)) {
    auto rrInfo = RetainReleaseInfo(decl);
    if (rrInfo.isImmortal())
      return ForeignReferenceTypeInfo::Immortal(decl,
                                                /*primarySuperclass=*/nullptr,
                                                /*isValid=*/rrInfo.isValid());
    else
      return ForeignReferenceTypeInfo::Shared(decl,
                                              /*primarySuperclass=*/nullptr,
                                              /*isLibkernObject=*/false,
                                              /*isValid=*/rrInfo.isValid());
  }

  return ForeignReferenceTypeInfo::Value();
}

ForeignReferenceTypeInfo ForeignReferenceTypeInfoRequest::evaluate(
    Evaluator &evaluator, ForeignReferenceTypeInfoDescriptor desc) const {

  // Decls belonging to a module-building Clang sub-instance are freed once that
  // sub-instance goes away, so this request must not cache decls allocated from
  // that sub-instance's clang::ASTContext.
  ASSERT(!desc.decl->getASTContext().getLangOpts().isCompilingModule() &&
         "caching FRT info for a decl from a transient Clang sub-instance");

  return importer::getUncachedForeignReferenceTypeInfo(desc.decl);
}

bool importer::diagnoseForeignReferenceType(
    const clang::CXXRecordDecl *decl, ClangImporter::Implementation &Impl) {

  // First, evaluate as a request. This does not emit diagnostics, but caches
  // the result for future requests. This ensures that we perform the checkFRT()
  // routine at most once for valid decls.
  auto info = evaluateOrDefault(Impl.SwiftContext.evaluator,
                                ForeignReferenceTypeInfoRequest({decl}), {});
  if (info.isValid())
    return true;

  // If the result was invalid, we need to run the underlying check again, but
  // this time with ClangImporter::Implemention in order to emit diagnostics.
  // This slow path does redundant work but only for invalid decls.
  auto infoAgain =
      ForeignReferenceTypeChecker(decl).withDiagnostics(Impl).check();
  // FIXME: this appears to be non-deterministic in some configurations
  // ASSERT(!infoAgain.isValid() && "FRT check should be deterministic");
  (void)infoAgain;
  return false;
}

static const clang::RecordDecl *
getReturnTypeAsRecordDeclPtr(const clang::NamedDecl *ND) {
  clang::QualType retTy;

  auto &clangCtx = ND->getASTContext();

  if (auto *CD = dyn_cast<clang::CXXConstructorDecl>(ND))
    retTy = clangCtx.getCanonicalTagType(CD->getParent());
  else if (auto *FD = dyn_cast<clang::FunctionDecl>(ND))
    retTy = FD->getReturnType();
  else if (auto *MD = dyn_cast<clang::ObjCMethodDecl>(ND))
    retTy = MD->getReturnType();
  else
    return nullptr;

  if (!retTy->isPointerOrReferenceType())
    return nullptr;
  // N.B. We can't use QualType::just getPointeeCXXRecordDecl here because we
  // also need to account for ObjC interop, where FRTs are clang::RecordDecls.
  return retTy->getPointeeType()->getAsRecordDecl();
}

/// Match a `[[swift_attr("...")]]` annotation on the given Clang decl.
///
/// \param decl The Clang declaration to inspect.
/// \param patterns List of (attribute name, value) pairs.
/// \returns The value for the first matching attribute, or `std::nullopt`.
template <typename T>
static std::optional<T>
matchSwiftAttr(const clang::Decl *decl,
               llvm::ArrayRef<std::pair<llvm::StringRef, T>> patterns) {
  if (!decl)
    return std::nullopt;

  for (const auto *swiftAttr : getSwiftAttrs(decl)) {
    for (const auto &p : patterns) {
      if (swiftAttr->getAttribute() == p.first)
        return p.second;
    }
  }
  return std::nullopt;
}

/// Determines the ownership convention of functions that return libkern's
/// OSMetaClassBase or one of its subclasses.
///
/// - Methods which start with "get" or "Get" are assumed to be getters.
///   They return at "+0" and the caller is not responsible for releasing the
///   returned object.
///
/// - All other methods are assumed to return at "+1", and the caller is
///   responsible for releasing the returned object.
///
/// \param decl The Clang function or method declaration to inspect.
/// \returns Matched `ResultConvention`, or `std::nullopt` if none applies.
static std::optional<ResultConvention>
getLibkernOwnershipOfReturnedFRT(const clang::NamedDecl *decl,
                                 ASTContext &ctx) {
  auto *func = dyn_cast<clang::FunctionDecl>(decl);
  if (!func)
    return std::nullopt;

  auto *recordDecl = getReturnTypeAsRecordDeclPtr(func);
  if (!recordDecl)
    return std::nullopt;

  recordDecl = recordDecl->getDefinition();
  if (!recordDecl)
    return std::nullopt;

  auto info = evaluateOrDefault(
      ctx.evaluator, ForeignReferenceTypeInfoRequest({recordDecl}), {});
  if (!info.isLibkernObject())
    return std::nullopt;

  if (!func->getIdentifier())
    return std::nullopt;

  auto consumeSynthesizedPrefixes = [](StringRef &funcName) -> bool {
    bool consumed = false;
    while (funcName.consume_front("__synthesizedVirtualCall_") ||
           funcName.consume_front("__synthesizedBaseCall_"))
      consumed = true;
    return consumed;
  };

  StringRef funcName = func->getName();
  // If this is a synthesized thunk, consume the prefix we added.
  if (func->isImplicit()) {
    if (!consumeSynthesizedPrefixes(funcName))
      return std::nullopt;
    if (funcName.starts_with("operator"))
      return std::nullopt;
  }

  // Strip leading underscores.
  funcName = funcName.substr(funcName.find_first_not_of('_'));

  if (funcName == "safeMetaCast" || funcName == "requiredMetaCast" ||
      funcName == "metaCast")
    return ResultConvention::Unowned;

  if (funcName.ends_with("Matching"))
    return std::nullopt;

  if (!funcName.starts_with("get") && !funcName.starts_with("Get"))
    return ResultConvention::Owned;

  return ResultConvention::Unowned;
}

/// Returns the convention given by SWIFT_RETURNED_AS_(UN)RETAINED_BY_DEFAULT
/// on \p decl itself, ignoring its bases.
static std::optional<ResultConvention>
getDefaultReturnConvention(const clang::Decl *decl) {
  return matchSwiftAttr<ResultConvention>(
      decl, {{"returned_as_unretained_by_default", ResultConvention::Unowned},
             {"returned_as_retained_by_default", ResultConvention::Owned}});
}

static void diagnoseMissingReturnsRetained(ClangImporter::Implementation &Impl,
                                           const ValueDecl *func,
                                           SourceLoc callSiteLoc) {
  auto &ctx = Impl.SwiftContext;
  auto *clangFunc = cast<clang::NamedDecl>(func->getClangDecl());

  if (!isa<clang::FunctionDecl, clang::ObjCMethodDecl>(clangFunc))
    // Ownership attrs are not yet supported for non-(functions|ObjCMethods),
    // in particular clang::BlockDecls and clang::VarDecls of function/block
    // pointers, so we exclude them from these diagnostics.
    //
    // Furthermore, we do not diagnose clang::FunctionTemplateDecls here;
    // instead, we need to diagnose calls to their specializations.
    return;

  if (const auto *methodDecl = dyn_cast<clang::CXXMethodDecl>(clangFunc)) {
    ASSERT((!isa<clang::CXXDeductionGuideDecl, clang::CXXDestructorDecl>(
               clangFunc)) &&
           "C++ deduction guides and destructors can't be called in Swift");

    if (methodDecl->isOverloadedOperator())
      return; // Ownership attrs are not yet supported for overloaded operators

    if (!methodDecl->isUserProvided())
      return; // Implicit methods shouldn't be diagnosed because users can't
              // annotate them
  }

  auto attrInfo = importer::ReturnOwnershipInfo(clangFunc);
  if (attrInfo.hasRetainAttr())
    return; // function is annotated, so it can't be missing

  auto *recordDecl = getReturnTypeAsRecordDeclPtr(clangFunc);
  if (!recordDecl)
    return; // Not returning a pointer to a clang::RecordDecl

  auto info =
      evaluateOrDefault(Impl.SwiftContext.evaluator,
                        ForeignReferenceTypeInfoRequest({recordDecl}), {});
  if (!info.isReference() || info.isImmortal())
    return; // recordDecl is not a shared reference type

  if (getDefaultReturnConvention(info.getDecl()))
    return;

  // If this returns OSMetaClassBase or one of its subclasses, rely on libkern's
  // ownership rules.
  if (getLibkernOwnershipOfReturnedFRT(clangFunc, ctx))
    return;

  // If we reached here, then we have a call to an unannotated, Clang-imported
  // function that returns a pointer to a shared reference type that doesn't
  // have a default return ownership convention. Emit diagnostics.

  ctx.Diags.diagnose(callSiteLoc, diag::unannotated_cxx_func_returning_frt,
                     func);

  Impl.diagnose(HeaderLoc{clangFunc->getLocation()},
                diag::unannotated_cxx_func_returning_frt_suggestion, func);
}

void ClangImporter::checkCalledClangFunction(const ValueDecl *func,
                                             SourceLoc callSiteLoc) {
  diagnoseMissingReturnsRetained(Impl, func, callSiteLoc);
}

std::optional<ResultConvention>
swift::importer::getOwnershipOfReturnedFRT(const clang::NamedDecl *decl,
                                           ASTContext &ctx) {

  auto attrInfo = importer::ReturnOwnershipInfo(decl);
  if (attrInfo.hasReturnsUnretained)
    return ResultConvention::Unowned;

  if (attrInfo.hasReturnsRetained)
    return ResultConvention::Owned;

  if (auto *recordDecl = getReturnTypeAsRecordDeclPtr(decl)) {
    if (auto convention = getDefaultReturnConvention(recordDecl))
      return convention;

    if (auto convention = getLibkernOwnershipOfReturnedFRT(decl, ctx))
      return convention;

    // FIXME: this is only here to preserve legacy behavior; we really shouldn't
    //        consider returned_as_unretained_by_default annotations on anything
    //        other than the "canonical" FRT base (the one whose retain/release
    //        methods we use)
    if (auto *cxxRecordDecl = dyn_cast<clang::CXXRecordDecl>(recordDecl);
        cxxRecordDecl && cxxRecordDecl->hasDefinition()) {
      std::optional<ResultConvention> baseConvention;
      cxxRecordDecl->forallBases([&baseConvention](auto *base) {
        if (!baseConvention)
          baseConvention = getDefaultReturnConvention(base);
        return true;
      });
      if (baseConvention)
        return baseConvention;
    }
  }

  return std::nullopt;
}

//===----------------------------------------------------------------------===//
// Foreign reference type retain/release operations
//===----------------------------------------------------------------------===//

/// Whether \p op is a valid retain/release operation for the foreign reference
/// type \p classDecl (\p isRetain selects which). If \p Impl is non-null, the
/// specific problem is diagnosed at \p loc; otherwise the check is silent (used
/// to disambiguate an overloaded operation name).
static bool checkRefCountOperation(const ClassDecl *classDecl, ValueDecl *op,
                                   bool isRetain, StringRef name,
                                   ClangImporter::Implementation *Impl,
                                   HeaderLoc loc) {
  auto diagnose = [&Impl, &loc](auto diag, auto &&...args) {
    if (Impl)
      Impl->diagnose(loc, diag, std::forward<decltype(args)>(args)...);
  };

  auto *fn = dyn_cast<FuncDecl>(op);
  if (!fn) {
    diagnose(diag::foreign_reference_types_retain_release_not_a_function_decl,
             !isRetain, name);
    return false;
  }

  if (fn->isStatic()) {
    diagnose(
        diag::foreign_reference_types_retain_release_not_an_instance_function,
        !isRetain, name);
    return false;
  }

  // Instance operations take no parameters; free operations take one.
  if (fn->getParameters()->size() != (fn->isInstanceMember() ? 0 : 1)) {
    diagnose(diag::foreign_reference_retain_release_param_type, !isRetain, name,
             classDecl->getNameStr());
    return false;
  }

  Type paramType;
  NominalTypeDecl *paramDecl;
  if (fn->isInstanceMember()) {
    paramDecl = cast<NominalTypeDecl>(fn->getParent());
    paramType = paramDecl->getDeclaredInterfaceType();
  } else {
    paramType = fn->getParameters()
                    ->get(0)
                    ->getInterfaceType()
                    ->lookThroughSingleOptionalType();
    paramDecl = paramType->getAnyNominal();
  }

  // The return type must be void or an integer
  auto resultTy = fn->getResultInterfaceType();
  bool validReturn =
      resultTy->isVoid() || resultTy->isUInt() || resultTy->isUInt8() ||
      resultTy->isUInt16() || resultTy->isUInt32() || resultTy->isUInt64() ||
      resultTy->isInt() || resultTy->isInt8() || resultTy->isInt16() ||
      resultTy->isInt32() || resultTy->isInt64();
  // A retain may also return the parameter (self) type
  if (isRetain && !validReturn)
    validReturn = resultTy->lookThroughSingleOptionalType()->isEqual(paramType);
  if (!validReturn) {
    diagnose(diag::foreign_reference_retain_release_return_type, !isRetain,
             name);
    return false;
  }

  // The operation must take the FRT as its parameter
  if (paramDecl != classDecl) {
    auto *cxxDecl = dyn_cast<clang::CXXRecordDecl>(classDecl->getClangDecl());
    auto *paramCxxDecl = dyn_cast_or_null<clang::CXXRecordDecl>(
        paramDecl ? paramDecl->getClangDecl() : nullptr);
    if (cxxDecl && paramCxxDecl && cxxDecl->isDerivedFrom(paramCxxDecl)) {
      // The parameter may also be one of the FRT's bases
    } else {
      diagnose(diag::foreign_reference_retain_release_param_type, !isRetain,
               name, classDecl->getNameStr());
      return false;
    }
  }
  return true;
}

/// Resolve and diagnose the retain (\p isRetain) or release operation for the
/// foreign reference type \p classDecl, based on the annotation read from
/// \p annotatedDecl. Returns null on any (semantic) error.
///
/// This performs semantic checking only: the caller guarantees, via
/// \c RetainReleaseInfo::checkShape, that \p annotatedDecl has exactly one
/// \c retain: and one \c release: attribute, and (via the FRT request) that
/// neither is immortal.
static ValueDecl *
resolveRefCountOperation(const ClassDecl *classDecl,
                         const ClassDecl *annotatedDecl, StringRef name,
                         bool isRetain, ClangImporter::Implementation &Impl) {
  auto *record = cast<clang::RecordDecl>(classDecl->getClangDecl());
  HeaderLoc loc(record->getLocation());

  ASSERT(!name.empty() &&
         "structural check should guarantee a retain/release attr");
  ASSERT(name != "immortal" && "immortal FRTs are handled before resolution");

  auto results = importer::getValueDeclsForName(
      const_cast<ClassDecl *>(annotatedDecl), name);

  // Pick the operation, silently disambiguating an overloaded name.
  ValueDecl *op = nullptr;
  if (results.size() == 1) {
    op = results.front();
  } else {
    for (auto *candidate : results) {
      if (!checkRefCountOperation(classDecl, candidate, isRetain, name,
                                  /*Impl=*/nullptr, loc))
        continue;
      if (op) {
        Impl.diagnose(loc,
                      diag::too_many_reference_type_retain_release_operations,
                      !isRetain, name, record);
        return nullptr;
      }
      op = candidate;
    }
  }

  if (!op) {
    Impl.diagnose(loc, diag::foreign_reference_types_cannot_find_retain_release,
                  !isRetain, name, record);
    if (!Impl.SwiftContext.LangOpts.DisableExperimentalClangImporterDiagnostics)
      Impl.diagnoseTopLevelValue(
          DeclName(Impl.SwiftContext.getIdentifier(name)));
    return nullptr;
  }

  checkRefCountOperation(classDecl, op, isRetain, name, &Impl, loc);

  // The compiler already takes care of reference counting, so explicitly
  // calling retain/release operations in Swift unbalances the reference count
  // and is likely a bug. Mark them as @unsafe(always), so that every use must
  // be acknowledged with 'unsafe'.
  Impl.markUnsafe(op, /*always=*/true);
  return op;
}

/// Synthesize an inline C++ method on \p clangDecl that forwards to \p baseFn.
/// Returns the synthesized method, or nullptr on failure.
///
/// Unlike SwiftDeclSynthesizer::synthesizeCXXForwardingMethod, this function
/// does not use Sema::SynthesizedFunctionScope (which is not re-entrant), so
/// it is safe to use during importing.
static const clang::CXXMethodDecl *
synthesizeForwardingRefCountMethod(clang::CXXRecordDecl *clangDecl,
                                   const clang::FunctionDecl *baseFn,
                                   ClangImporter::Implementation &Impl) {
  if (!baseFn)
    return nullptr;
  auto &clangCtx = Impl.getClangASTContext();
  auto &clangSema = Impl.getClangSema();

  clang::QualType methodType = clangCtx.getFunctionType(
      clangCtx.VoidTy, {}, clang::FunctionProtoType::ExtProtoInfo{});

  auto loc = baseFn->getLocation();
  auto &ident = clangCtx.Idents.get("__synthesized_lifetimeAccessor_" +
                                    baseFn->getNameAsString());
  clang::DeclarationName methodName(&ident);
  auto method = clang::CXXMethodDecl::Create(
      clangCtx, clangDecl, baseFn->getSourceRange().getBegin(),
      clang::DeclarationNameInfo(methodName, clang::SourceLocation()),
      methodType, clangCtx.getTrivialTypeSourceInfo(methodType), clang::SC_None,
      /*usesFPIntrin=*/false, /*isInline=*/true,
      clang::ConstexprSpecKind::Unspecified, baseFn->getSourceRange().getEnd());
  method->setImplicit();
  method->setImplicitlyInline();
  method->setAccess(clang::AccessSpecifier::AS_public);
  method->addAttr(clang::NoDebugAttr::CreateImplicit(clangCtx));

  clang::Expr *argExpr =
      clang::CXXThisExpr::Create(clangCtx, clang::SourceLocation(),
                                 method->getThisType(), /*IsImplicit=*/false);

  if (auto calledMethod = dyn_cast<clang::CXXMethodDecl>(baseFn)) {
    if (calledMethod->isStatic())
      return nullptr;
    auto memberExpr = clangSema.BuildMemberExpr(
        argExpr, /*isArrow=*/true, loc, clang::NestedNameSpecifierLoc(),
        clang::SourceLocation(),
        const_cast<clang::CXXMethodDecl *>(calledMethod),
        clang::DeclAccessPair::make(
            const_cast<clang::CXXMethodDecl *>(calledMethod), clang::AS_public),
        /*HadMultipleCandidates=*/false, calledMethod->getNameInfo(),
        clangCtx.BoundMemberTy, clang::VK_PRValue, clang::OK_Ordinary);
    auto memberCall =
        clangSema.BuildCallExpr(nullptr, memberExpr, clang::SourceLocation(),
                                {}, clang::SourceLocation());
    ASSERT(memberCall.isUsable());
    method->setBody(clang::CompoundStmt::Create(
        clangCtx, {memberCall.get()}, clang::FPOptionsOverride(), loc, loc));
  } else {
    clang::Expr *fnExpr = clang::DeclRefExpr::Create(
        clangCtx, clang::NestedNameSpecifierLoc(), clang::SourceLocation(),
        const_cast<clang::FunctionDecl *>(baseFn),
        /*RefersToEnclosingVariableOrCapture=*/false, loc, baseFn->getType(),
        clang::VK_LValue);
    auto call =
        clangSema.BuildCallExpr(nullptr, fnExpr, clang::SourceLocation(),
                                {argExpr}, clang::SourceLocation());
    if (!call.isUsable())
      return nullptr;
    method->setBody(clang::CompoundStmt::Create(
        clangCtx, {call.get()}, clang::FPOptionsOverride(), loc, loc));
  }
  return method;
}

/// Synthesize forwarding retain/release methods on the derived FRT \p decl that
/// performs the derived-to-base adjustment on behalf of Swift. This function
/// assumes both the derived and base types have reachable definitions.
static std::pair<const clang::CXXMethodDecl *, const clang::CXXMethodDecl *>
synthesizeInheritedRefCountOperations(ClassDecl *decl,
                                      clang::CXXRecordDecl *clangDecl,
                                      const clang::FunctionDecl *baseRetainFn,
                                      const clang::FunctionDecl *baseReleaseFn,
                                      ClangImporter::Implementation &Impl) {
  auto &context = Impl.SwiftContext;
  auto &clangCtx = Impl.getClangASTContext();

  auto synthesizedRetain =
      synthesizeForwardingRefCountMethod(clangDecl, baseRetainFn, Impl);
  auto synthesizedRelease =
      synthesizeForwardingRefCountMethod(clangDecl, baseReleaseFn, Impl);
  if (!synthesizedRetain || !synthesizedRelease)
    return {nullptr, nullptr};

  // Add attributes to class.
  clangDecl->addAttr(clang::SwiftAttrAttr::Create(
      clangCtx,
      context.AllocateCopy("retain:." + synthesizedRetain->getNameAsString())));
  clangDecl->addAttr(clang::SwiftAttrAttr::Create(
      clangCtx, context.AllocateCopy("release:." +
                                     synthesizedRelease->getNameAsString())));

  // Update the Swift type
  auto importRefCountOp = [&](const clang::CXXMethodDecl *op) {
    auto importedOp = cast<ValueDecl>(Impl.importDecl(op, Impl.CurrentVersion));
    Impl.markMemberSynthesizedPerType(importedOp);
    decl->addMember(importedOp);
    decl->addMemberToLookupTable(importedOp);
  };
  importRefCountOp(synthesizedRetain);
  importRefCountOp(synthesizedRelease);

  return {synthesizedRetain, synthesizedRelease};
}

void importer::checkRetainReleaseFunctions(
    ClassDecl *classDecl, ClangImporter::Implementation &Impl) {
  auto *recordDecl = cast<clang::RecordDecl>(classDecl->getClangDecl());
  auto *cxxRecordDecl = dyn_cast<clang::CXXRecordDecl>(recordDecl);
  auto frtInfo =
      evaluateOrDefault(Impl.SwiftContext.evaluator,
                        ForeignReferenceTypeInfoRequest({recordDecl}), {});

  // Where classDecl inherits its FRT annotations. When this is null, classDecl
  // (i.e., recordDecl) is directly annotated itself (i.e., does not inherit).
  auto *baseCxxRecordDecl =
      dyn_cast_or_null<clang::CXXRecordDecl>(frtInfo.getDecl());

  // Imported class of whatever was annotated.
  // FIXME: should not be necessary to keep track of this, it is confusing.
  const ClassDecl *annotatedClassDecl = classDecl;

  // Compare canonical decls: frtInfo may name a different redeclaration of
  // recordDecl, which is not inheritance.
  if (cxxRecordDecl && baseCxxRecordDecl &&
      baseCxxRecordDecl->getCanonicalDecl() != cxxRecordDecl->getCanonicalDecl())
    annotatedClassDecl = cast<ClassDecl>(
        Impl.importDecl(baseCxxRecordDecl, Impl.CurrentVersion));
  else
    baseCxxRecordDecl = nullptr;

  // Check that the record carrying the retain:/release: attributes has exactly
  // one of each. Only diagnose when those attributes are on this type, to avoid
  // repeating diagnostics once per derived type.
  //
  // frtInfo names the declaration the annotation was found on, which for a
  // forward-declared type need not be the one classDecl was imported from.
  const clang::RecordDecl *annotatedDecl =
      baseCxxRecordDecl ? baseCxxRecordDecl
                        : (frtInfo.getDecl() ? frtInfo.getDecl() : recordDecl);

  auto rrInfo = RetainReleaseInfo(annotatedDecl);
  if (!rrInfo.checkShape(/*Impl=*/baseCxxRecordDecl ? nullptr : &Impl))
    return;

  if (!frtInfo.isValid())
    // If this FRT is invalid for any other reason, do not resolve or synthesize
    // retain/release operations and just bail.
    return;

  // Immortal FRTs have no custom reference counting, so there is nothing to
  // resolve or synthesize.
  if (frtInfo.isImmortal()) {
    Impl.setForeignReferenceTypeOperations(recordDecl, /*retain=*/nullptr,
                                           /*release=*/nullptr);
    return;
  }

  auto isReachable = [&Impl](const clang::CXXRecordDecl *Decl) -> bool {
    if (!Decl->getDefinition())
      return false;
    clang::Sema::SFINAETrap trap(Impl.getClangSema());
    return Impl.getClangSema().hasReachableDefinition(
        const_cast<clang::CXXRecordDecl *>(Decl));
  };

  auto markUnreachable = [&]() {
    Impl.markUnavailable(classDecl,
                         "foreign reference type '" +
                             classDecl->getNameStr().str() +
                             "' has unreachable definition");
    Impl.UnusableForeignTypes[classDecl] = UnusableForeignType(
        classDecl,
        UnusableForeignType::Reason::UnreachableForeignReferenceType);
  };

  // An FRT by inheritance must have a reachable definition; check that here.
  // (A directly-annotated FRT may be forward-declared.)
  if (baseCxxRecordDecl &&
      (!isReachable(cxxRecordDecl) || !isReachable(baseCxxRecordDecl))) {
    markUnreachable();
    return;
  }

  // Resolve (and semantically diagnose) the retain/release operations.
  ValueDecl *retainOp = resolveRefCountOperation(classDecl, annotatedClassDecl,
                                                 rrInfo.getRetain(),
                                                 /*isRetain=*/true, Impl);
  ValueDecl *releaseOp = resolveRefCountOperation(classDecl, annotatedClassDecl,
                                                  rrInfo.getRelease(),
                                                  /*isRetain=*/false, Impl);

  const clang::FunctionDecl *retainFn = nullptr;
  const clang::FunctionDecl *releaseFn = nullptr;

  // Look through a cloned (inherited) member to the original base method,
  // without forcing any synthesis (getCalledBaseCxxMethod would call
  // getBody()).
  auto baseClangFn = [&](ValueDecl *op) {
    if (auto *original = Impl.getOriginalForClonedMember(op))
      op = original;
    return dyn_cast_or_null<clang::FunctionDecl>(op->getClangDecl());
  };

  if (baseCxxRecordDecl && retainOp && releaseOp) {
    // FRT annotation was inherited: always synthesize forwarding methods that
    // call the base's operations, performing the derived-to-base adjustment.
    std::tie(retainFn, releaseFn) = synthesizeInheritedRefCountOperations(
        classDecl, const_cast<clang::CXXRecordDecl *>(cxxRecordDecl),
        baseClangFn(retainOp), baseClangFn(releaseOp), Impl);
  } else if (!baseCxxRecordDecl && retainOp && releaseOp) {
    // FRT annotation appears directly on clangDecl/cxxDecl.
    retainFn = baseClangFn(retainOp);
    releaseFn = baseClangFn(releaseOp);

    // Operations that take a base of the FRT are only usable through the FRT's
    // definition, since converting to the base depends on its layout.
    auto takesBase = [&](const clang::FunctionDecl *fn) {
      if (!cxxRecordDecl || !fn)
        return false;

      const clang::CXXRecordDecl *self = nullptr;
      if (auto *method = dyn_cast<clang::CXXMethodDecl>(fn)) {
        self = method->getParent();
      } else if (fn->getNumParams() == 1) {
        self = fn->getParamDecl(0)->getType()->getPointeeCXXRecordDecl();
      }
      // An operation taking anything else is invalid and diagnosed elsewhere.
      if (!self ||
          self->getCanonicalDecl() == cxxRecordDecl->getCanonicalDecl())
        return false;
      auto *def = cxxRecordDecl->getDefinition();
      return !def || def->isDerivedFrom(self);
    };
    bool retainTakesBase = takesBase(retainFn);
    bool releaseTakesBase = takesBase(releaseFn);
    if ((retainTakesBase || releaseTakesBase) && !isReachable(cxxRecordDecl)) {
      markUnreachable();
      return;
    }

    // Swift passes a pointer to the FRT, so wrap base operations inside
    // forwarding methods on the FRT that convert `this` to the base.
    auto *cxxDeclMut = const_cast<clang::CXXRecordDecl *>(cxxRecordDecl);
    if (retainTakesBase) {
      if (auto *retainThunk =
              synthesizeForwardingRefCountMethod(cxxDeclMut, retainFn, Impl))
        retainFn = retainThunk;
    }
    if (releaseTakesBase) {
      if (auto *releaseThunk =
              synthesizeForwardingRefCountMethod(cxxDeclMut, releaseFn, Impl))
        releaseFn = releaseThunk;
    }
  }
  Impl.setForeignReferenceTypeOperations(recordDecl, retainFn, releaseFn);
}

bool importer::isOverrideOfRetainReleaseMethod(
    const clang::CXXMethodDecl *method, StringRef swiftBaseName,
    Evaluator &evaluator) {
  // Member retain/release operations take no arguments.
  if (method->size_overridden_methods() == 0 || method->getNumParams() != 0)
    return false;

  const clang::CXXRecordDecl *record = method->getParent();
  auto recordFRTInfo = evaluateOrDefault(
      evaluator, ForeignReferenceTypeInfoRequest({record}), {});
  if (!recordFRTInfo.isReference() || !recordFRTInfo.isValid() ||
      recordFRTInfo.isImmortal())
    return false;

  const auto *annotated =
      dyn_cast_or_null<clang::CXXRecordDecl>(recordFRTInfo.getDecl());
  if (!annotated || !annotated->getDefinition())
    return false;
  annotated = annotated->getDefinition();

  RetainReleaseInfo rrInfo(annotated);
  if (!rrInfo.isValid())
    return false;

  auto isRetainOrRelease = [&](StringRef op) {
    return op.consume_front(".") && op == swiftBaseName;
  };

  if (!isRetainOrRelease(rrInfo.getRetain()) &&
      !isRetainOrRelease(rrInfo.getRelease()))
    return false;

  // 'method' must override a method declared in the annotated record or one of
  // its bases; otherwise it overrides a method of some other base.
  llvm::SmallVector<const clang::CXXMethodDecl *, 4> worklist(
      method->overridden_methods());
  llvm::SmallPtrSet<const clang::CXXMethodDecl *, 4> visited;

  while (!worklist.empty()) {
    auto *currentMethod = worklist.pop_back_val();
    if (!visited.insert(currentMethod).second)
      continue;

    auto *currentRecord = currentMethod->getParent();

    if (currentRecord->getCanonicalDecl() == annotated->getCanonicalDecl() ||
        annotated->isDerivedFrom(currentRecord))
      return true;

    worklist.append(currentMethod->begin_overridden_methods(),
                    currentMethod->end_overridden_methods());
  }

  return false;
}

//===----------------------------------------------------------------------===//
// Unusable foreign types
//===----------------------------------------------------------------------===//

/// Whether Swift copies and destroys the imported C++ record \p structDecl only
/// through its C++ copy constructor and destructor, rather than field-wise.
/// Uses the same rules as \c AddressOnlyCXXClangRecordTypeInfo in IRGen.
static bool isCopiedAndDestroyedByCxx(const StructDecl *structDecl) {
  auto *cxxRecord =
      dyn_cast_or_null<clang::CXXRecordDecl>(structDecl->getClangDecl());
  return cxxRecord && structDecl->isCxxNonTrivial() &&
         importer::findCopyConstructor(cxxRecord) &&
         importer::findNonTrivialDestructor(cxxRecord);
}

/// Whether \p nominal is an unsafe pointer type.
static bool isUnsafePointer(const NominalTypeDecl *nominal) {
  auto &ctx = nominal->getASTContext();
  return nominal == ctx.getUnsafePointerDecl() ||
         nominal == ctx.getUnsafeMutablePointerDecl() ||
         nominal == ctx.getUnsafeBufferPointerDecl() ||
         nominal == ctx.getUnsafeMutableBufferPointerDecl();
}

/// Calls \p fn on each nominal type that values of \p type hold by value,
/// i.e., each nominal type in \p type except parent types of nested types,
/// pointees of unsafe pointers, and parameter and result types of C function
/// pointers. Stops when \p fn returns true.
///
/// If \p usableTypes is non-null, skips the types in it, and adds each type in
/// \p type for which \p fn returned false for every nominal type it holds. So
/// \p fn must return the same result whenever it is called on a nominal type.
static void
forEachNominalHeldByValue(Type type,
                          llvm::function_ref<bool(NominalTypeDecl *)> fn,
                          UsableForeignTypeCache *usableTypes = nullptr) {
  class Walker : public TypeWalker {
    llvm::function_ref<bool(NominalTypeDecl *)> Fn;
    UsableForeignTypeCache *UsableTypes;

    /// Skips the children of \p ty, which holds no other nominal type that
    /// \p Fn needs to be called on.
    Action skipUsable(Type ty) {
      if (UsableTypes)
        UsableTypes->insert(ty->getCanonicalType());
      return Action::SkipNode;
    }

  public:
    Walker(llvm::function_ref<bool(NominalTypeDecl *)> fn,
           UsableForeignTypeCache *usableTypes)
        : Fn(fn), UsableTypes(usableTypes) {}

    Action walkToTypePre(Type ty) override {
      if (UsableTypes && UsableTypes->contains(ty->getCanonicalType()))
        return Action::SkipNode;

      // Copying a C function pointer doesn't copy any values of its parameter
      // or result types.
      if (auto *fnTy = ty->getAs<AnyFunctionType>())
        if (fnTy->getRepresentation() ==
            FunctionTypeRepresentation::CFunctionPointer)
          return skipUsable(ty);

      if (auto *nominal = ty->getAnyNominal()) {
        if (Fn(nominal))
          return Action::Stop;

        // A nominal type that is neither generic nor nested holds no other
        // type.
        auto *nominalTy = ty->getAs<NominalType>();
        if (nominalTy && !nominalTy->hasGenericArgs() &&
            !nominalTy->getParent())
          return skipUsable(ty);

        if (isUnsafePointer(nominal))
          return skipUsable(ty);
      }

      // A value of Outer<T>.Inner does not hold an Outer<T>, so do not visit
      // parent types. Inner's storage may use T, though, so visit generic
      // arguments of parent types.
      auto *genericTy = ty->getAs<AnyGenericType>();
      if (!genericTy)
        return Action::Continue;
      for (auto *level = genericTy; level;) {
        if (auto *levelNominalTy = dyn_cast<NominalType>(level)) {
          for (Type arg : levelNominalTy->getGenericArgs()) {
            if (arg.walk(*this))
              return Action::Stop;
          }
        }
        Type parent = level->getParent();
        level = parent ? parent->getAs<AnyGenericType>() : nullptr;
      }
      return skipUsable(ty);
    }

    Action walkToTypePost(Type ty) override {
      // Reached only if Fn returned false for every nominal type in ty.
      if (UsableTypes)
        UsableTypes->insert(ty->getCanonicalType());
      return Action::Continue;
    }
  };

  type->getCanonicalType().walk(Walker(fn, usableTypes));
}

bool importer::hasExposedStorage(const NominalTypeDecl *nominal) {
  // Copying a class reference doesn't copy the object, and the storage of a
  // resilient type is not visible to clients.
  if (!isa<StructDecl, EnumDecl>(nominal) || nominal->isResilient())
    return false;
  auto *structDecl = dyn_cast<StructDecl>(nominal);
  return !structDecl || !isCopiedAndDestroyedByCxx(structDecl);
}

namespace {
/// Finds the unusable foreign types exposed by nominal types, caching results.
///
/// Storage can be recursive (e.g. `struct S { var kids: [S] }`), so this uses
/// Tarjan's strongly connected components algorithm where every type in
/// a component exposes every other.
class UnusableForeignTypeFinder {
  ClangImporter::Implementation &Impl;

  struct Node {
    unsigned Index;
    unsigned LowLink;
    UnusableForeignType Found;
  };

  /// The types on \c Stack, i.e., types whose component is not complete yet.
  llvm::DenseMap<NominalTypeDecl *, Node> Nodes;
  SmallVector<NominalTypeDecl *, 8> Stack;
  unsigned NextIndex = 0;

public:
  explicit UnusableForeignTypeFinder(ClangImporter::Implementation &impl)
      : Impl(impl) {}

  UnusableForeignType find(NominalTypeDecl *nominal) {
    unsigned lowLink = 0;
    UnusableForeignType found;
    visitHeldType(nominal, lowLink, found);
    ASSERT(Nodes.empty() && Stack.empty());
    return found;
  }

private:
  /// Visits a type \p held that the type being visited holds by value.
  ///
  /// Lowers \p lowLink if \p held is in a component that isn't complete yet,
  /// and sets \p found if \p held exposes an unusable type.
  void visitHeldType(NominalTypeDecl *held, unsigned &lowLink,
                     UnusableForeignType &found) {
    if (held->hasNoExposedUnusableForeignTypes())
      return;

    auto cached = Impl.UnusableForeignTypes.find(held);
    if (cached != Impl.UnusableForeignTypes.end()) {
      if (!found)
        found = cached->second;
      return;
    }

    if (!hasExposedStorage(held)) {
      held->setNoExposedUnusableForeignTypes();
      return;
    }

    if (!Nodes.count(held))
      visitStorage(held);

    // If the type is still on the stack, it's in the same component as a type
    // being visited. Its result is combined when that component is complete.
    auto node = Nodes.find(held);
    if (node != Nodes.end()) {
      lowLink = std::min(lowLink, node->second.LowLink);
      return;
    }

    if (held->hasNoExposedUnusableForeignTypes())
      return;
    if (!found)
      found = Impl.UnusableForeignTypes.lookup(held);
  }

  void visitStorage(NominalTypeDecl *nominal) {
    if (auto *stats = Impl.SwiftContext.Stats)
      ++stats->getFrontendCounters().UnusableForeignTypeStorageVisits;

    unsigned index = NextIndex++;
    Nodes[nominal] = {index, index, UnusableForeignType()};
    Stack.push_back(nominal);

    unsigned lowLink = index;
    UnusableForeignType found;
    auto visitType = [&](Type type) {
      forEachNominalHeldByValue(type, [&](NominalTypeDecl *held) {
        visitHeldType(held, lowLink, found);
        return false;
      });
    };

    if (auto *structDecl = dyn_cast<StructDecl>(nominal)) {
      for (auto *field : structDecl->getStoredProperties())
        visitType(field->getInterfaceType());

      // Fields of C++ base classes count as fields of the derived record.
      auto *cxxRecord =
          dyn_cast_or_null<clang::CXXRecordDecl>(structDecl->getClangDecl());
      if (cxxRecord && cxxRecord->hasDefinition()) {
        for (auto &base : cxxRecord->bases()) {
          auto *baseRecord = base.getType()->getAsCXXRecordDecl();
          if (!baseRecord)
            continue;
          auto *baseDecl = dyn_cast_or_null<NominalTypeDecl>(
              Impl.importDecl(baseRecord, Impl.CurrentVersion));
          if (!baseDecl)
            continue;

          // Skip base classes that are unusable but whose derived classes are
          // usable.
          auto unusableBase = Impl.UnusableForeignTypes.lookup(baseDecl);
          if (unusableBase && unusableBase.getDecl() == baseDecl &&
              !UnusableForeignType::isInheritedByDerivedClasses(
                  unusableBase.getReason()))
            continue;

          visitHeldType(baseDecl, lowLink, found);
        }
      }
    } else {
      for (auto *element : cast<EnumDecl>(nominal)->getAllElements())
        if (element->hasAssociatedValues())
          visitType(element->getPayloadInterfaceType());
    }

    auto &node = Nodes[nominal];
    node.LowLink = lowLink;
    node.Found = found;
    if (lowLink != index)
      return;

    // This type is the root of a complete component, which consists of the
    // types above it on the stack.
    auto members = ArrayRef<NominalTypeDecl *>(Stack).drop_front(
        llvm::find(Stack, nominal) - Stack.begin());
    for (auto *member : members)
      if (!found)
        found = Nodes[member].Found;
    for (auto *member : members) {
      Nodes.erase(member);
      if (found)
        Impl.UnusableForeignTypes[member] = found;
      else
        member->setNoExposedUnusableForeignTypes();
    }
    Stack.truncate(Stack.size() - members.size());
  }
};
} // end anonymous namespace

UnusableForeignType ClangImporter::Implementation::exposesUnusableForeignType(
    CanType type, UsableForeignTypeCache &usableTypes) {
  if (UnusableForeignTypes.empty() || !type || type->hasError())
    return UnusableForeignType();

  if (auto *stats = SwiftContext.Stats)
    ++stats->getFrontendCounters().UnusableForeignTypeQueries;

  if (usableTypes.contains(type))
    return UnusableForeignType();

  UnusableForeignType found;
  forEachNominalHeldByValue(
      type,
      [&](NominalTypeDecl *nominal) {
        // Avoid constructing a finder if the result is already known.
        if (nominal->hasNoExposedUnusableForeignTypes())
          return false;
        auto known = UnusableForeignTypes.find(nominal);
        if (known != UnusableForeignTypes.end()) {
          found = known->second;
          return true;
        }
        found = UnusableForeignTypeFinder(*this).find(nominal);
        return bool(found);
      },
      &usableTypes);
  return found;
}

/// Emits notes that point to the C++ declarations that make \p type unusable,
/// if any.
static void
noteUnusableForeignTypeCause(ClangImporter::Implementation &Impl,
                             UnusableForeignType type) {
  using Reason = UnusableForeignType::Reason;
  // The %select index of diag::protected_special_member_here.
  auto getMemberKind = [](Reason reason) -> std::optional<unsigned> {
    switch (reason) {
    case Reason::UnreachableForeignReferenceType:
    case Reason::TrivialABICxxRecord:
      return std::nullopt;
    case Reason::ProtectedDestructor:
      return 0;
    case Reason::ProtectedCopyConstructor:
      return 1;
    case Reason::ProtectedMoveConstructor:
      return 2;
    }
    llvm_unreachable("unhandled reason");
  };
  auto memberKind = getMemberKind(type.getReason());
  if (!memberKind)
    return;

  auto *cxxRecord =
      dyn_cast_or_null<clang::CXXRecordDecl>(type.getDecl()->getClangDecl());
  if (!cxxRecord)
    return;
  auto protectedMember = findProtectedSpecialMember(cxxRecord);
  if (!protectedMember)
    return;
  auto loc = Impl.importSourceLoc(protectedMember->member->getLocation());
  if (loc.isInvalid())
    return;
  Impl.SwiftContext.Diags.diagnose(loc, diag::protected_special_member_here,
                                   *memberKind);
}

/// Returns the outermost function, property, or top-level code enclosing \p DC,
/// or null if \p DC is a type, an extension, or a file.
///
/// An accessor counts as the declaration of its storage, e.g., the getter of a
/// lazy property, which contains the property's initializer.
static const Decl *getOutermostEnclosingDecl(const DeclContext *DC) {
  const Decl *result = nullptr;
  for (; !DC->isModuleScopeContext() && !DC->isTypeContext();
       DC = DC->getParent()) {
    if (auto *accessor = dyn_cast_or_null<AccessorDecl>(DC->getAsDecl())) {
      auto *storage = accessor->getStorage();
      auto *var = dyn_cast<VarDecl>(storage);
      auto *binding = var ? var->getParentPatternBinding() : nullptr;
      result = binding ? static_cast<const Decl *>(binding) : storage;
    } else if (auto *D = DC->getAsDecl()) {
      result = D;
    } else if (auto *init = dyn_cast<PatternBindingInitializer>(DC)) {
      result = init->getBinding();
    }
  }
  return result;
}

/// Diagnoses a use of \p type at \p loc in \p DC if it exposes an unusable
/// foreign type, at most once per unusable type in the outermost declaration
/// enclosing \p DC, or in \p fallbackEnclosing if there is none. Returns true
/// if \p type exposes an unusable type.
static bool diagnoseUnusableForeignTypeUse(ClangImporter::Implementation &Impl,
                                           UsableForeignTypeCache &usableTypes,
                                           Type type, SourceLoc loc,
                                           const DeclContext *DC,
                                           const Decl *fallbackEnclosing) {
  if (!type || type->hasError() || loc.isInvalid())
    return false;
  type = type->getWithoutSpecifierType();
  UnusableForeignType unusable =
      Impl.exposesUnusableForeignType(type->getCanonicalType(), usableTypes);
  if (!unusable)
    return false;

  // Encountered some unusable foreign type. Diagnose it once per outermost
  // enclosing declaration.
  auto *decl = unusable.getDecl();
  const Decl *enclosing = getOutermostEnclosingDecl(DC);
  if (!enclosing)
    enclosing = fallbackEnclosing;
  if (enclosing &&
      !Impl.DiagnosedUnusableForeignTypes.insert({enclosing, decl}).second)
    return true; // Already diagnosed
  Impl.SwiftContext.Diags.diagnose(loc, diag::unusable_foreign_type_use, type,
                                   decl,
                                   static_cast<unsigned>(unusable.getReason()));
  noteUnusableForeignTypeCause(Impl, unusable);
  return true;
}

/// Whether \c diagnoseUnusableForeignTypesInDecl checks the signature of \p D.
static bool hasSignatureCheckedForUnusableForeignTypes(const Decl *D) {
  // Accessors are covered by their storage declaration.
  if (D->isImplicit() || isa<AccessorDecl>(D))
    return false;

  // The initializers of a pattern binding are checked instead of its
  // variables, so only a binding with an uninitialized entry is checked.
  if (auto *PBD = dyn_cast<PatternBindingDecl>(D)) {
    for (auto i : range(PBD->getNumPatternEntries())) {
      if (!PBD->isExplicitlyInitialized(i))
        return true;
    }
    return false;
  }

  return isa<AbstractFunctionDecl, SubscriptDecl, EnumElementDecl,
             ExtensionDecl, TypeAliasDecl>(D);
}

/// Diagnoses the types in the signature of \p D that expose unusable foreign
/// types.
static void
diagnoseUnusableForeignTypesInDecl(ClangImporter::Implementation &Impl,
                                   UsableForeignTypeCache &usableTypes,
                                   const Decl *D) {
  if (!hasSignatureCheckedForUnusableForeignTypes(D) || D->isInvalid()) {
    return;
  }
  auto check = [&](Type type, SourceLoc loc) {
    diagnoseUnusableForeignTypeUse(Impl, usableTypes, type,
                                   loc.isValid() ? loc : D->getLoc(),
                                   D->getDeclContext(),
                                   /*fallbackEnclosing=*/D);
  };
  auto checkParams = [&check](const ParameterList *params) {
    if (params) {
      for (auto *param : *params)
        check(param->getInterfaceType(), param->getStartLoc());
    }
  };

  if (auto *PBD = dyn_cast<PatternBindingDecl>(D)) {
    for (auto i : range(PBD->getNumPatternEntries())) {
      // The initializer expression is diagnosed instead.
      if (PBD->isExplicitlyInitialized(i))
        continue;
      PBD->getPattern(i)->forEachVariable(
          [&](VarDecl *var) { check(var->getInterfaceType(), var->getLoc()); });
    }
    return;
  }

  if (auto *AFD = dyn_cast<AbstractFunctionDecl>(D)) {
    // 'self' is covered by the extension or type declaration.
    checkParams(AFD->getParameters());
    if (auto *FD = dyn_cast<FuncDecl>(AFD))
      check(FD->getResultInterfaceType(), FD->getLoc());
    return;
  }

  if (auto *SD = dyn_cast<SubscriptDecl>(D)) {
    checkParams(SD->getIndices());
    check(SD->getElementInterfaceType(), SD->getLoc());
    return;
  }

  if (auto *EED = dyn_cast<EnumElementDecl>(D)) {
    checkParams(EED->getParameterList());
    return;
  }

  if (auto *ED = dyn_cast<ExtensionDecl>(D)) {
    check(ED->getExtendedType(), ED->getLoc());
    return;
  }

  if (auto *TAD = dyn_cast<TypeAliasDecl>(D)) {
    check(TAD->getUnderlyingType(), TAD->getLoc());
    return;
  }
}

/// Diagnoses the innermost subexpression of \p E, a type-checked expression in
/// \p DC, whose type exposes an unusable foreign type.
static void
diagnoseUnusableForeignTypesInExpr(ClangImporter::Implementation &Impl,
                                   UsableForeignTypeCache &usableTypes,
                                   const Expr *E, const DeclContext *DC) {
  class DiagnoseWalker : public ASTWalker {
    ClangImporter::Implementation &Impl;
    UsableForeignTypeCache &UsableTypes;
    const DeclContext *DC;

  public:
    DiagnoseWalker(ClangImporter::Implementation &Impl,
                   UsableForeignTypeCache &usableTypes, const DeclContext *DC)
        : Impl(Impl), UsableTypes(usableTypes), DC(DC) {}

    // Nested local declarations other than pattern bindings, and macro
    // expansions, are type-checked separately, so they are diagnosed
    // separately.
    PreWalkAction walkToDeclPre(Decl *D) override {
      return Action::VisitChildrenIf(isa<PatternBindingDecl>(D) ||
                                     isa<MacroExpansionDecl>(D));
    }

    MacroWalking getMacroWalkingBehavior() const override {
      return MacroWalking::Arguments;
    }

    // Type annotations and closure parameter lists contain no expressions.
    PreWalkAction walkToTypeReprPre(TypeRepr *T) override {
      return Action::SkipNode();
    }
    PreWalkAction walkToParameterListPre(ParameterList *PL) override {
      return Action::SkipNode();
    }

    // Post-order, so that the error is on the innermost offending expression.
    PostWalkResult<Expr *> walkToExprPost(Expr *E) override {
      if (diagnoseUnusableForeignTypeUse(Impl, UsableTypes, E->getType(),
                                         E->getLoc(), DC,
                                         /*fallbackEnclosing=*/nullptr))
        return Action::Stop();
      return Action::Continue(E);
    }
  };

  DiagnoseWalker walker(Impl, usableTypes, DC);
  const_cast<Expr *>(E)->walk(walker);
}

void ClangImporter::recordDeclForUnusableForeignTypeCheck(const Decl *D) {
  if (hasSignatureCheckedForUnusableForeignTypes(D))
    Impl.PendingUnusableForeignTypeChecks.emplace_back(D);
}

void ClangImporter::recordExprForUnusableForeignTypeCheck(
    const Expr *E, const DeclContext *DC) {
  Impl.PendingUnusableForeignTypeChecks.emplace_back(E, DC);
}

void ClangImporter::diagnoseUnusableForeignTypes() {
  // Nothing can expose an unusable type if no imported type is unusable.
  // Keep the checks, in case a later call imports one.
  auto &pending = Impl.PendingUnusableForeignTypeChecks;
  if (pending.empty() || Impl.UnusableForeignTypes.empty())
    return;

  FrontendStatsTracer tracer(Impl.SwiftContext.Stats,
                             "diagnose-unusable-foreign-types");
  UsableForeignTypeCache usableTypes;
  // A check may type-check code that was not type-checked yet, which records
  // more checks.
  while (!pending.empty()) {
    std::vector<PendingUnusableForeignTypeCheck> checks;
    checks.swap(pending);
    for (auto &check : checks) {
      if (auto *decl = check.getDecl()) {
        diagnoseUnusableForeignTypesInDecl(Impl, usableTypes, decl);
      } else {
        auto [expr, dc] = check.getExpr();
        diagnoseUnusableForeignTypesInExpr(Impl, usableTypes, expr, dc);
      }
    }
  }
}

//===----------------------------------------------------------------------===//
// Unsafe projection ("__fooUnsafe") analysis
//===----------------------------------------------------------------------===//

bool importer::clangTypeIsForeignReference(const clang::QualType type,
                                           ASTContext &ctx) {
  if (!type->isPointerOrReferenceType())
    return false;
  auto *pointee = type->getPointeeType().getCanonicalType()->getAsRecordDecl();
  return pointee && isForeignReferenceRecord(pointee, ctx.evaluator);
}

static bool hasCustomCopyOrMoveConstructor(const clang::CXXRecordDecl *decl) {
  return decl->hasUserDeclaredCopyConstructor() ||
         decl->hasUserDeclaredMoveConstructor();
}

bool importer::isSwiftClassType(const clang::CXXRecordDecl *decl) {
  // Swift type must be annotated with external_source_symbol attribute.
  auto essAttr = decl->getAttr<clang::ExternalSourceSymbolAttr>();
  if (!essAttr || essAttr->getLanguage() != "Swift" ||
      essAttr->getDefinedIn().empty() || essAttr->getUSR().empty())
    return false;

  // Ensure that the baseclass is swift::RefCountedClass.
  auto baseDecl = decl->getDefinition();
  if (!baseDecl)
    return false;
  do {
    if (baseDecl->getNumBases() != 1)
      return false;
    auto baseClassSpecifier = *baseDecl->bases_begin();
    auto Ty = baseClassSpecifier.getType();
    auto nextBaseDecl = Ty->getAsCXXRecordDecl();
    if (!nextBaseDecl)
      return false;
    baseDecl = nextBaseDecl->getDefinition();
    if (!baseDecl)
      return false;
  } while (baseDecl->getName() != "RefCountedClass");

  return true;
}

static bool anySubobjectsSelfContained(const clang::CXXRecordDecl *decl) {
  // std::pair and std::tuple might have copy and move constructors, or base
  // classes with copy and move constructors, but they are not self-contained
  // types, e.g. `std::pair<UnsafeType, T>`.
  if (decl->isInStdNamespace() &&
      (decl->getName() == "pair" || decl->getName() == "tuple"))
    return false;

  if (!decl->getDefinition())
    return false;

  if (hasCustomCopyOrMoveConstructor(decl) || importer::hasOwnedValueAttr(decl))
    return true;

  auto checkType = [](clang::QualType t) {
    // N.B. Use Type::getAsCXXRecordDecl() rather than reaching for
    // RecordType::getDecl(): the latter can be any declaration of the record,
    // and Swift attributes are not propagated across redeclarations.
    if (auto *cxxRecord = t->getAsCXXRecordDecl())
      return anySubobjectsSelfContained(cxxRecord);

    return false;
  };

  return anySubobjectTypeSatisfies(decl, checkType);
}

std::optional<importer::CxxUnsafetyReason>
importer::shouldRenameCXXMethodAsUnsafe(const clang::CXXMethodDecl *method,
                                        ASTContext &ctx,
                                        bool ignoreReturnsIndependentValue) {
  // Returning the reason rather than reporting it through an out-parameter
  // keeps the verdict and its explanation inseparable.
  auto safe = []() -> std::optional<CxxUnsafetyReason> { return std::nullopt; };
  auto unsafe = [](CxxUnsafetyReason reason)
      -> std::optional<CxxUnsafetyReason> { return reason; };

  // The user explicitly acknowledged this method's unsafety
  // and asked us to import it as is anyway. No renaming needed.
  if (!ignoreReturnsIndependentValue && hasUnsafeAPIAttr(method))
    return safe();

  // If it's a static method, it cannot project anything. It's fine.
  if (method->isOverloadedOperator() || method->isStatic() ||
      isa<clang::CXXConstructorDecl>(method))
    return safe();

  // begin and end methods likely return an iterator, so they're unsafe.
  // This is required so that automatic the conformance to RAC works properly.
  if (method->getNameAsString() == "begin" ||
      method->getNameAsString() == "end")
    return unsafe(CxxUnsafetyReason::IteratorFromBeginEnd);

  // The user vouched for this method's safety. This doesn't apply to begin and
  // end, whose renamed spellings the conformance to RAC relies on.
  if (hasSwiftAttribute(method, {"safe"}))
    return safe();

  // A method template returning one of its own template parameters returns
  // whatever type the caller picked, not a projection of 'this'.
  if (auto *primary = method->getPrimaryTemplate()) {
    auto *parmType = primary->getTemplatedDecl()
                         ->getReturnType()
                         ->getAs<clang::TemplateTypeParmType>();
    if (parmType &&
        parmType->getDepth() == primary->getTemplateParameters()->getDepth())
      return safe();
  }

  if (clangTypeIsForeignReference(method->getReturnType(), ctx))
    return safe();

  auto *parentDecl = method->getParent();
  auto parentQualType = method->getASTContext().getCanonicalTagType(parentDecl);

  bool parentIsSelfContained =
      !clangTypeIsForeignReference(parentQualType, ctx) &&
      anySubobjectsSelfContained(parentDecl);

  // If it returns a pointer or reference from an owned parent, that's a
  // projection (unsafe).
  if (method->getReturnType()->isPointerType() ||
      method->getReturnType()->isReferenceType())
    return parentIsSelfContained ? unsafe(CxxUnsafetyReason::PointerProjection)
                                 : safe();

  // Check if it's one of the known unsafe methods we currently
  // mark as safe by default.
  if (isUnsafeStdMethod(method))
    return unsafe(CxxUnsafetyReason::KnownUnsafeStdMethod);

  // Try to figure out the semantics of the return type. If it's a
  // pointer/iterator, it's unsafe.
  if (auto *cxxRecordReturnType =
          method->getReturnType()->getAsCXXRecordDecl()) {
    if (isSwiftClassType(cxxRecordReturnType))
      return safe();

    clang::Sema &sema = ctx.getClangModuleLoader()->getClangSema();
    if (hasIteratorAPIAttr(cxxRecordReturnType) ||
        hasIteratorCategoryOrIteratorConcept(sema, cxxRecordReturnType))
      return unsafe(CxxUnsafetyReason::ReturnsIterator);

    // Mark this as safe to help our diganostics down the road.
    if (!cxxRecordReturnType->getDefinition()) {
      return safe();
    }

    // A projection of a view type (such as a string_view) from a self
    // contained parent is a proejction (unsafe).
    if (!anySubobjectsSelfContained(cxxRecordReturnType) &&
        isViewType(sema, cxxRecordReturnType)) {
        return parentIsSelfContained ? unsafe(CxxUnsafetyReason::ViewProjection)
                                     : safe();
    }
  }

  // Otherwise, it's safe.
  return safe();
}

std::optional<importer::RedundantReturnsIndependentValue>
importer::getRedundantReturnsIndependentValue(const clang::FunctionDecl *decl,
                                              ASTContext &ctx) {
  // A declaration the importer synthesized (e.g. to call a virtual method)
  // copies the annotation of the one it wraps, which is diagnosed instead.
  if (decl->isImplicit() || !hasUnsafeAPIAttr(decl))
    return std::nullopt;

  // In a template instantiation, a result type spelled in terms of a template
  // parameter may need the annotation for other template arguments. The class
  // a constructor produces always depends on them.
  if (auto *pattern = decl->getTemplateInstantiationPattern()) {
    if (isa<clang::CXXConstructorDecl>(decl) ||
        pattern->getReturnType()->isInstantiationDependentType())
      return std::nullopt;
  }

  using Kind = RedundantReturnsIndependentValue::Kind;
  auto redundant = [](Kind kind, clang::QualType type) {
    return RedundantReturnsIndependentValue{kind, type};
  };

  // A constructor's return type is 'void'; the value it produces is its class.
  bool isConstructor = isa<clang::CXXConstructorDecl>(decl);
  clang::QualType resultType =
      isConstructor ? decl->getASTContext().getCanonicalTagType(
                          cast<clang::CXXConstructorDecl>(decl)->getParent())
                    : decl->getReturnType();

  std::optional<RedundantReturnsIndependentValue> result;
  if (resultType->isVoidType())
    result = redundant(Kind::ReturnsVoid, resultType);
  else if (clangTypeIsForeignReference(resultType, ctx))
    result = redundant(resultType->isPointerType()
                           ? Kind::ReturnsPointerToForeignReference
                           : Kind::ReturnsReferenceToForeignReference,
                       resultType->getPointeeType());
  // A pointer or reference may point into storage the result depends on.
  else if (!resultType->isPointerOrReferenceType() &&
           evaluateOrDefault(
               ctx.evaluator,
               ClangTypeEscapability(
                   {resultType->getUnqualifiedDesugaredType(), nullptr}),
               CxxEscapability::Unknown) == CxxEscapability::Escapable)
    result = redundant(isConstructor ? Kind::ConstructsEscapable
                                     : Kind::ReturnsEscapable,
                       resultType);
  if (!result)
    return std::nullopt;

  // The annotation also keeps a method that would otherwise be considered a
  // projection (e.g. one returning an iterator) from being renamed as unsafe.
  if (auto *method = dyn_cast<clang::CXXMethodDecl>(decl))
    if (shouldRenameCXXMethodAsUnsafe(method, ctx,
                                      /*ignoreReturnsIndependentValue=*/true))
      return std::nullopt;

  return result;
}

const clang::SwiftAttrAttr *
importer::getStableViewAttr(const clang::FunctionDecl *decl) {
  // The importer may import an earlier redeclaration than the annotated one,
  // e.g. the declaration of a member function rather than its out-of-line
  // definition. The most recent one inherits the annotations of all others.
  for (const auto *attr :
       decl->getMostRecentDecl()->specific_attrs<clang::SwiftAttrAttr>())
    if (attr->getAttribute() == "stable_view")
      return attr;
  return nullptr;
}

std::optional<importer::RedundantStableView>
importer::getRedundantStableView(const clang::FunctionDecl *decl,
                                 ASTContext &ctx) {
  if (decl->isImplicit() || !getStableViewAttr(decl))
    return std::nullopt;

  using Kind = RedundantStableView;
  if (isa<clang::CXXConstructorDecl>(decl))
    return Kind::Constructor;

  const clang::FunctionDecl *pattern = decl->getTemplateInstantiationPattern();

  // Only a std::span, a __counted_by pointer, a reference or a __single pointer
  // can be wrapped in cells, which C++ can mutate through aliases.
  if (!pattern || !pattern->getReturnType()->isInstantiationDependentType()) {
    clang::QualType resultType = decl->getReturnType();
    // A __single pointer is only wrapped if it is imported as an
    // Unsafe[Mutable]Pointer<T>, i.e. points to a complete object type that is
    // not a foreign reference type.
    auto isWrappableSinglePointer = [&] {
      if (!isSinglePointerType(resultType))
        return false;
      clang::QualType pointee = resultType->getPointeeType();
      return !pointee->isIncompleteType() && !pointee->isFunctionType() &&
             !clangTypeIsForeignReference(resultType, ctx);
    };
    if (resultType->isLValueReferenceType() || isWrappableSinglePointer()) {
      if (decl->isOverloadedOperator())
        return Kind::OverloadedOperator;
    } else {
      const auto *CAT = resultType->getAs<clang::CountAttributedType>();
      const auto *record = resultType->getAsTagDecl();
      bool isStdSpan =
          record && record->isInStdNamespace() && record->getName() == "span";
      if (!isStdSpan && (!CAT || CAT->isCountInBytes()))
        return Kind::UnsupportedResult;
    }
  }

  // The type of 'this' if it is a 'lifetimebound' source.
  auto getLifetimeboundThisType = [](const clang::FunctionDecl *fn) {
    const auto *method = dyn_cast<clang::CXXMethodDecl>(fn);
    if (!method || !method->isImplicitObjectMemberFunction() ||
        !getFirstImplicitObjectParamAnnotation<clang::LifetimeBoundAttr>(
            method))
      return clang::QualType();
    return method->getThisType();
  };

  // Whether a 'lifetimebound' source is a foreign reference type may depend on
  // the template arguments. This includes 'this' in a member of a class
  // template.
  if (pattern) {
    clang::QualType thisType = getLifetimeboundThisType(pattern);
    if (!thisType.isNull() && thisType->isInstantiationDependentType())
      return std::nullopt;
    for (const auto *param : pattern->parameters())
      if (param->hasAttr<clang::LifetimeBoundAttr>() &&
          param->getType()->isInstantiationDependentType())
        return std::nullopt;
  }

  clang::QualType thisType = getLifetimeboundThisType(decl);
  if (!thisType.isNull() && clangTypeIsForeignReference(thisType, ctx))
    return std::nullopt;
  if (llvm::any_of(decl->parameters(), [&](const clang::ParmVarDecl *param) {
        return param->hasAttr<clang::LifetimeBoundAttr>() &&
               clangTypeIsForeignReference(param->getType(), ctx);
      }))
    return std::nullopt;
  return Kind::NoForeignReferenceSource;
}

/// Whether a note at \p loc would land in a system header. Such a note names
/// something the user cannot annotate (a libc++ implementation detail, say), so
/// it is dropped in favour of explaining a type they control.
static bool isInSystemHeader(const clang::Decl *decl) {
  return decl->getASTContext().getSourceManager().isInSystemHeader(
      decl->getLocation());
}

/// Emit the note explaining \p explanation at \p loc.
static void
diagnoseUnsafetyReason(ClangImporter::Implementation &Impl, HeaderLoc loc,
                       importer::CxxUnsafetyExplanation explanation) {
  bool named = explanation.culprit;
  StringRef culprit = named ? explanation.culprit->getName() : StringRef();
  auto note = [&](auto &&...args) { Impl.diagnose(loc, args...); };

  switch (explanation.reason) {
  case importer::CxxUnsafetyReason::IteratorFromBeginEnd:
    return note(diag::cxx_unsafe_iterator_from_begin_end);
  case importer::CxxUnsafetyReason::PointerProjection:
    return note(diag::cxx_unsafe_pointer_projection);
  case importer::CxxUnsafetyReason::KnownUnsafeStdMethod:
    return note(diag::cxx_unsafe_known_std_method);
  case importer::CxxUnsafetyReason::ReturnsIterator:
    return note(diag::cxx_unsafe_returns_iterator);
  case importer::CxxUnsafetyReason::ViewProjection:
    return note(diag::cxx_unsafe_view_projection);

  case importer::CxxUnsafetyReason::UnsafeField:
    return note(diag::cxx_unsafe_field, named, culprit);
  case importer::CxxUnsafetyReason::ExplicitAnnotation:
    return note(diag::cxx_unsafe_explicit_annotation, named,
                         culprit);
  case importer::CxxUnsafetyReason::IndirectView:
    return note(diag::cxx_unsafe_indirect_view);
  case importer::CxxUnsafetyReason::UnsafeTemplateArgument:
    assert(explanation.argument && "template argument reason without one");
    return note(diag::cxx_unsafe_template_argument, explanation.base != nullptr,
                explanation.base, explanation.argument);
  case importer::CxxUnsafetyReason::NonEscapableTemplateArgument:
    assert(explanation.argument && "template argument reason without one");
    return note(diag::cxx_unsafe_nonescapable_template_argument,
                explanation.base != nullptr, explanation.base,
                explanation.argument);
  }
  llvm_unreachable("covered switch");
}

/// Emit the note explaining \p unknown at \p loc.
static void
diagnoseUnknownEscapability(ClangImporter::Implementation &Impl, HeaderLoc loc,
                            importer::CxxUnknownEscapabilityReason reason,
                            const clang::NamedDecl *culpritDecl) {
  bool named = culpritDecl;
  StringRef culprit = named ? culpritDecl->getName() : StringRef();
  auto note = [&](auto &&...args) { Impl.diagnose(loc, args...); };
  switch (reason) {
  case importer::CxxUnknownEscapabilityReason::ConditionalArgument:
    return note(diag::cxx_unknown_escapability_conditional_argument, named,
                culprit);
  case importer::CxxUnknownEscapabilityReason::CannotDeriveFromMembers:
    return note(diag::cxx_unknown_escapability_cannot_derive);
  case importer::CxxUnknownEscapabilityReason::NonEscapableMember:
    // Named only when the member belongs to the type being explained, as below.
    return note(diag::cxx_unknown_escapability_nonescapable_member, named,
                culprit);
  case importer::CxxUnknownEscapabilityReason::Pointer:
    // Named only when the member belongs to the type being explained; the
    // traversal is flattened, so otherwise the caller follows the chain to the
    // record that owns it.
    return note(diag::cxx_unknown_escapability_pointer, named,
                         culprit);
  }
  llvm_unreachable("covered switch");
}

/// Clang does not copy attributes from a class template to its explicit
/// specializations, or to the instantiations of its partial specializations.
/// If \p decl is one of those and has no escapability annotation of its own,
/// return the primary template and the escapability annotation on it, which
/// \p decl does not inherit.
static std::pair<const clang::ClassTemplateDecl *, const clang::SwiftAttrAttr *>
getUninheritedEscapabilityAnnotation(const clang::RecordDecl *decl) {
  auto *spec = dyn_cast<clang::ClassTemplateSpecializationDecl>(
      decl->getDefinitionOrSelf());
  if (!spec)
    return {};
  // An instantiation of the primary template has its annotations.
  if (!spec->isExplicitSpecialization() &&
      !isa<clang::ClassTemplatePartialSpecializationDecl *>(
          spec->getSpecializedTemplateOrPartial()))
    return {};
  if (llvm::any_of(spec->specific_attrs<clang::SwiftAttrAttr>(),
                   importer::isEscapabilityAnnotation))
    return {};

  auto *primary = spec->getSpecializedTemplate();
  for (auto *attr : primary->getTemplatedDecl()
                        ->getDefinitionOrSelf()
                        ->specific_attrs<clang::SwiftAttrAttr>())
    if (importer::isEscapabilityAnnotation(attr))
      return {primary, attr};
  return {};
}

/// Explain why \p recordDecl, imported as a class if \p isClass, is unsafe.
/// \p explainedRecords guards against explaining a record twice.
static void explainRecord(
    ClangImporter::Implementation &Impl, const clang::RecordDecl *recordDecl,
    bool isClass, SourceLoc useLoc,
    llvm::SmallPtrSetImpl<const clang::RecordDecl *> &explainedRecords) {
  if (importer::hasSwiftAttributeOnAnyRedecl(recordDecl,
                                             {"unsafe", "unsafe(always)"}))
    return;

  // Unknown escapability is the root cause when it applies, and it is what the
  // user can act on. The safety walk falls through it to the fields, so without
  // this a conditionally-escapable type such as std::shared_ptr would be
  // explained by whichever raw pointer its implementation happens to hold.
  //
  // Follow the chain of blame to its end, so the last note lands on the type
  // whose annotation would settle the question. The visited set both prevents
  // cycles and bounds the walk.
  llvm::SmallPtrSet<const clang::RecordDecl *, 4> visited;
  bool explained = false;
  for (const clang::RecordDecl *current = recordDecl;
       current && visited.insert(current).second;) {
    auto unknown =
        importer::explainUnknownEscapability(current, Impl.SwiftContext);
    if (!unknown)
      break;
    explained = true;

    // We can have a chain of reasons why a type is considered unsafe. Follow
    // the chain to the record that owns the culprit and let it explain itself,
    // rather than attributing its member here.
    const clang::RecordDecl *next = nullptr;
    if (unknown->owner &&
        unknown->owner->getCanonicalDecl() != current->getCanonicalDecl())
      next = unknown->owner;
    else if (auto *asRecord =
                 dyn_cast_or_null<clang::RecordDecl>(unknown->culprit);
             asRecord && asRecord != current)
      next = asRecord;

    if (!isInSystemHeader(current)) {
      // Naming the record the explanation moves to, not its member: the next
      // note describes that record.
      HeaderLoc loc(current->getLocation(), useLoc);
      if (next)
        diagnoseUnknownEscapability(
            Impl, loc,
            importer::CxxUnknownEscapabilityReason::ConditionalArgument, next);
      else
        diagnoseUnknownEscapability(Impl, loc, unknown->reason,
                                    unknown->culprit);

      // The specialization may have been meant to carry the annotation of its
      // primary template, which Clang does not propagate to it.
      if (auto [primary, attr] = getUninheritedEscapabilityAnnotation(current);
          attr)
        Impl.diagnose(
            HeaderLoc(attr->getLocation(), useLoc),
            diag::cxx_unknown_escapability_specialization_not_annotated,
            primary, importer::getPrettySwiftAttributeName(attr));
    }

    current = next;
  }
  if (explained)
    return;

  if (isInSystemHeader(recordDecl))
    return;

  auto unsafe =
      importer::explainRecordUnsafety(recordDecl, Impl.SwiftContext, isClass);
  if (!unsafe)
    return;
  diagnoseUnsafetyReason(Impl, HeaderLoc(recordDecl->getLocation(), useLoc),
                         *unsafe);

  // A type imported as a class can be unsafe because of a template argument
  // that is unsafe on its own; let the argument explain itself too.
  if (unsafe->reason == importer::CxxUnsafetyReason::UnsafeTemplateArgument)
    if (auto *argument = dyn_cast_or_null<clang::RecordDecl>(unsafe->culprit))
      if (explainedRecords.insert(argument).second)
        explainRecord(Impl, argument, /*isClass=*/false, useLoc,
                      explainedRecords);
}

void ClangImporter::diagnoseCxxUnsafetyReason(const ValueDecl *decl, Type type,
                                              SourceLoc useLoc) {
  if (decl)
    if (auto *original = Impl.getOriginalForClonedMember(decl))
      decl = original;
  if (auto *func = dyn_cast_or_null<FuncDecl>(decl))
    if (auto *original = Impl.getOriginalForVirtualThunk(func))
      decl = original;

  // A declaration: explain which rule made this method unsafe.
  if (decl && decl->hasClangNode()) {
    auto *clangDecl = decl->getClangNode().getAsDecl();

    // As for types below, a note in a system header names something the user
    // cannot annotate -- 'begin' on std::vector, say -- so it is dropped.
    if (isInSystemHeader(clangDecl))
      return;

    // An annotation written in the header speaks for itself, whatever kind of
    // declaration carries it.
    if (auto *named = dyn_cast_or_null<clang::NamedDecl>(clangDecl))
      if (importer::hasSwiftAttribute(named, {"unsafe", "unsafe(always)"}))
        return;

    // Lifetime inference records its reason when it adds the attribute, since
    // inferred annotations might make it impossible to reconstruct the same
    // decision later.
    auto recorded = Impl.LifetimeUnsafetyReasons.find(decl);
    if (recorded != Impl.LifetimeUnsafetyReasons.end()) {
      Impl.diagnose(HeaderLoc(clangDecl->getLocation(), useLoc),
                    recorded->second);
      return;
    }

    if (auto *method = dyn_cast_or_null<clang::CXXMethodDecl>(clangDecl)) {
      // A method returning a non-escapable value is explained by the lifetime
      // analysis above, if at all, not by the heuristic.
      if (auto reason = Impl.isUncheckedCxxProjection(method)) {
        diagnoseUnsafetyReason(Impl,
                               HeaderLoc(method->getLocation(), useLoc),
                               {*reason, nullptr});
        return;
      }
    }
  }

  // A type: explain which part of the record is responsible.
  if (!type)
    return;
  auto *nominal = type->getAnyNominal();
  if (!nominal || !nominal->hasClangNode())
    return;
  auto *recordDecl =
      dyn_cast_or_null<clang::RecordDecl>(nominal->getClangNode().getAsDecl());
  if (!recordDecl)
    return;
  llvm::SmallPtrSet<const clang::RecordDecl *, 4> explainedRecords;
  explainedRecords.insert(recordDecl);
  explainRecord(Impl, recordDecl, isa<ClassDecl>(nominal), useLoc,
                explainedRecords);
}

//===----------------------------------------------------------------------===//
// SWIFT_REFCOUNTED_PTR
//===----------------------------------------------------------------------===//

CustomAttr *importer::getRefCountedPtrAttr(Decl *decl) {
  for (auto *attr : decl->getAttrs().getAttributes<CustomAttr>()) {
    auto *typeRepr = attr->getTypeRepr();
    if (typeRepr && typeRepr->isSimpleUnqualifiedIdentifier("_refCountedPtr"))
      return attr;
  }

  return nullptr;
}

/// Whether \p decl is annotated with SWIFT_REFCOUNTED_PTR
static bool hasRefCountedPtrSwiftAttr(const clang::CXXRecordDecl *decl) {
  return llvm::any_of(
      getSwiftAttrs(decl), [](const clang::SwiftAttrAttr *attr) {
        return attr->getAttribute().starts_with("@_refCountedPtr");
      });
}

ClangImporter::Implementation::RefCountedPtrInfo
ClangImporter::Implementation::validateRefCountedPtr(NominalTypeDecl *Record) {
  using Error = RefCountedPtrInfo::Error;

  auto *customAttr = getRefCountedPtrAttr(Record);
  if (!customAttr)
    return RefCountedPtrInfo::notAnnotated();

  auto &info = getRecordInfo(Record);
  if (info.refCountedPtr.isValidated())
    return info.refCountedPtr;

  // Until we cache the result below, reentrant calls return this placeholder.
  info.refCountedPtr = RefCountedPtrInfo::notAnnotated();

  StringRef toRawPtrName;
  for (auto arg : *customAttr->getArgs()) {
    if (arg.getLabel().str() == "ToRawPointer") {
      if (const auto *literal = dyn_cast<StringLiteralExpr>(arg.getExpr()))
        toRawPtrName = literal->getValue();
    }
  }

  if (toRawPtrName.empty()) {
    info.refCountedPtr = RefCountedPtrInfo::missingRawPtr();
    return info.refCountedPtr;
  }

  // What we will build RefCountedPtrInfo result out of
  ValueDecl *toRawPtrFunc = nullptr;
  Error toRawPtrError = Error::NoError;
  ConstructorDecl *toSmartPtrCtor = nullptr;
  Error toSmartPtrError = Error::NoError;

  // What toRawPtrFunc returns a pointer to (if it has the right signature)
  Type pointeeType;

  auto toRawPtrResults = getValueDeclsForName(Record, toRawPtrName);
  if (toRawPtrResults.empty()) {
    toRawPtrError = Error::LookupFailure;
  } else if (toRawPtrResults.size() > 1) {
    toRawPtrError = Error::LookupAmbiguity;
  } else {
    // If this is not a function, RefCountedPtrInfo records NotAFunction.
    toRawPtrFunc = toRawPtrResults.front();
    if (auto *func = dyn_cast<FuncDecl>(toRawPtrFunc)) {
      auto returnType =
          func->getResultInterfaceType()->lookThroughSingleOptionalType();
      if (func->getParameters()->size() != 0 || !returnType->getClassDecl())
        toRawPtrError = Error::WrongSignature;
      else
        pointeeType = returnType;
    }
  }

  auto *clangRecord =
      dyn_cast_or_null<clang::CXXRecordDecl>(Record->getClangDecl());
  if (!clangRecord) {
    toSmartPtrError = Error::LookupFailure;
  } else {
    // We accept a constructor whose parameter imports as the foreign
    // reference type. In C++ that means a raw pointer (T*, possibly
    // const-qualified) or an lvalue reference (T&, possibly
    // const-qualified). We rank candidates so that more-specific
    // forms win when several are available:
    //   T*  >  const T*  >  T&  >  const T&
    // Duplicates of the best rank are ambiguous. Rvalue-reference and
    // deleted ctors aren't bridgeable. The selected constructor is
    // relied on during SILGen to introduce implicit bridging.
    std::optional<int> selectedRank;
    declareImplicitConstructors(clangRecord);
    for (auto *clangCtor : clangRecord->ctors()) {
      if (clangCtor->isDeleted() || clangCtor->getNumParams() != 1)
        continue;

      clang::QualType paramTy = clangCtor->getParamDecl(0)->getType();
      int rank;
      if (paramTy->isLValueReferenceType()) {
        rank = paramTy->getPointeeType().isConstQualified() ? 3 : 2;
      } else if (paramTy->isPointerType()) {
        rank = paramTy->getPointeeType().isConstQualified() ? 1 : 0;
      } else {
        // Not a pointer or lvalue reference (e.g., rvalue ref).
        continue;
      }

      if (clangCtor->isInvalidDecl())
        continue;

      auto *ctor = dyn_cast_or_null<ConstructorDecl>(
          importDecl(clangCtor, CurrentVersion));
      if (!ctor || ctor->getParameters()->size() != 1)
        continue;
      Type ctorParamType = ctor->getParameters()->get(0)->getInterfaceType();
      if (!ctorParamType->isForeignReferenceType())
        continue;

      if (!selectedRank || rank < *selectedRank) {
        toSmartPtrCtor = ctor;
        selectedRank = rank;
        toSmartPtrError = Error::NoError;
      } else if (rank == *selectedRank) {
        toSmartPtrError = Error::LookupAmbiguity;
      }
    }

    if (!toSmartPtrCtor) {
      toSmartPtrError = Error::LookupFailure;
    } else if (toSmartPtrError == Error::NoError && pointeeType) {
      // The constructor must take what toRawPtrFunc returns.
      Type ctorParamType =
          toSmartPtrCtor->getParameters()->get(0)->getInterfaceType();
      if (!ctorParamType->lookThroughSingleOptionalType()->isEqual(pointeeType))
        toSmartPtrError = Error::WrongSignature;
    }
  }

  info.refCountedPtr =
      RefCountedPtrInfo(toRawPtrName, toRawPtrFunc, toRawPtrError,
                        toSmartPtrCtor, toSmartPtrError);
  return info.refCountedPtr;
}

bool ClangImporter::Implementation::RefCountedPtrInfo::diagnose(
    Implementation &Impl, const clang::TagDecl *decl) const {
  // Emit a note about decl, which is the last argument of every note
  bool diagnosed = false;
  auto note = [&](auto diagID, auto... args) {
    Impl.addImportDiagnostic(decl, Diagnostic(diagID, args..., decl),
                             decl->getLocation());
    diagnosed = true;
  };

  switch (toRawPtrAndError.getInt()) {
  case Error::NoError:
    break;
  case Error::Missing:
    note(diag::refcounted_ptr_missing_torawpointer);
    break;
  case Error::LookupFailure:
    note(diag::refcounted_ptr_torawpointer_lookup_failure,
         Impl.SwiftContext.AllocateCopy(toRawPtrName.str()));
    break;
  case Error::LookupAmbiguity:
    note(diag::refcounted_ptr_torawpointer_lookup_ambiguity,
         Impl.SwiftContext.AllocateCopy(toRawPtrName.str()));
    break;
  case Error::NotAFunction:
    note(diag::refcounted_ptr_torawpointer_not_function,
         toRawPtrAndError.getPointer());
    break;
  case Error::WrongSignature:
    note(diag::refcounted_ptr_torawpointer_wrong_signature,
         toRawPtrAndError.getPointer());
    break;
  case Error::NotYetValidated:
    llvm_unreachable("diagnosing an unvalidated annotation");
  }

  switch (toSmartPtrAndError.getInt()) {
  case Error::NoError:
  case Error::Missing: // Not annotated, which is not an error
    break;
  case Error::LookupFailure:
    note(diag::refcounted_ptr_ctor_lookup_failure);
    break;
  case Error::LookupAmbiguity:
    note(diag::refcounted_ptr_ctor_lookup_ambiguity);
    break;
  case Error::WrongSignature:
    note(diag::refcounted_ptr_ctor_wrong_parameter_type);
    break;
  case Error::NotAFunction:
    llvm_unreachable("a constructor is always a function");
  case Error::NotYetValidated:
    llvm_unreachable("diagnosing an unvalidated annotation");
  }

  return diagnosed;
}

VarDecl *ClangImporter::Implementation::lookupAndImportAsReference(
    NominalTypeDecl *Record) {
  bool isAnnotated = getRefCountedPtrAttr(Record);
  auto *clangRecord =
      dyn_cast_or_null<clang::CXXRecordDecl>(Record->getClangDecl());

  // Only a C++ record can inherit .asReference from an annotated base
  if (!isAnnotated && !clangRecord)
    return nullptr;

  if (!isAnnotated && isa<ClassDecl>(Record))
    // TODO: diagnose a type that has (or inherits) both foreign reference type
    // and SWIFT_REFCOUNTED_PTR annotations
    return nullptr;

  auto &info = getRecordInfo(Record);
  if (info.asReference.isLoaded())
    return info.asReference.get();

  // Note: from here onward, if we return early or re-enter this function for
  // Record before returning, callers will pick up the nullptr cached here
  info.asReference.set(nullptr);

  FuncDecl *toRawPtrFunc = nullptr;
  if (isAnnotated) {
    toRawPtrFunc = validateRefCountedPtr(Record).getToRawPtr();
    if (!toRawPtrFunc)
      return nullptr;
  } else {
    // An unannotated C++ struct with an annotated public base gets an
    // .asReference that calls the base's ToRawPointer function, but is not
    // implicitly bridged, since it is not annotated itself
    auto isAnnotatedBase = [](const clang::CXXBaseSpecifier *base,
                              clang::CXXBasePath &) -> bool {
      auto *baseRecord = base->getType()->getAsCXXRecordDecl();
      baseRecord = baseRecord ? baseRecord->getDefinition() : nullptr;
      return baseRecord && hasRefCountedPtrSwiftAttr(baseRecord);
    };
    clang::CXXBasePaths paths;
    if (!clangRecord->lookupInBases(isAnnotatedBase, paths))
      return nullptr;

    // The annotated base must be unique, unambiguous, and reached only
    // through public bases
    auto &clangCtx = clangRecord->getASTContext();
    clang::CanQualType baseType =
        clangCtx.getCanonicalType(paths.front().back().Base->getType());
    for (const auto &path : paths) {
      if (clangCtx.getCanonicalType(path.back().Base->getType()) != baseType ||
          path.Access != clang::AS_public)
        return nullptr;
    }
    if (paths.isAmbiguous(baseType))
      return nullptr;

    // The annotated base must be imported to validate its annotation, which
    // also names the ToRawPointer function; errors are diagnosed on the base
    auto *baseRecord = dyn_cast_or_null<NominalTypeDecl>(importDecl(
        baseType->getAsCXXRecordDecl()->getDefinition(), CurrentVersion));
    if (!baseRecord)
      return nullptr;
    auto baseInfo = validateRefCountedPtr(baseRecord);
    if (baseInfo.hasError())
      return nullptr;

    auto toRawPtrResults =
        getValueDeclsForName(Record, baseInfo.getToRawPtrName());
    if (toRawPtrResults.size() != 1)
      return nullptr;
    toRawPtrFunc = dyn_cast<FuncDecl>(toRawPtrResults.front());
    if (!toRawPtrFunc)
      return nullptr;
  }

  SwiftDeclSynthesizer synth{*this};
  auto *asReference = synth.createSmartPtrBridgingProperty(toRawPtrFunc);
  markMemberSynthesizedPerType(asReference);
  Record->addMember(asReference);

  info.asReference.set(asReference);
  return asReference;
}

ConstructorDecl *
ClangImporter::getRefCountedPtrBridgingCtor(NominalTypeDecl *smartPtr) {
  return Impl.validateRefCountedPtr(smartPtr).getToSmartPtr();
}

CxxSendability
ClangTypeSendability::evaluate(Evaluator &evaluator,
                               CxxSendabilityDescriptor desc) const {
  llvm::SmallVector<const clang::RecordDecl *, 4> stack;
  llvm::SmallPtrSet<const clang::RecordDecl *, 4> seen;
  bool hasUnknown = false;

  auto maybePushToStack = [&](const clang::RecordDecl *record) {
    auto *definition = record->getDefinition();
    if (!definition)
      hasUnknown = true;
    else if (seen.insert(definition).second)
      stack.push_back(definition);
  };

  maybePushToStack(desc.decl);

  while (!stack.empty()) {
    auto *record = stack.pop_back_val();

    // '~Sendable' suppresses the conformance.
    if (hasSwiftAttributeOnAnyRedecl(record, {"~Sendable"}))
      return CxxSendability::NonSendable;
    // Explicitly conforms to Sendable.
    if (hasSwiftAttributeOnAnyRedecl(record, {"@Sendable"}))
      continue;

    if (auto *cxxRecord = dyn_cast<clang::CXXRecordDecl>(record))
      for (auto base : cxxRecord->bases()) {
        if (auto *baseRecord = base.getType()->getAsRecordDecl())
          maybePushToStack(baseRecord);
        else
          hasUnknown = true;
      }

    for (auto *field : record->fields()) {
      if (importer::hasSwiftAttribute(field,
                                      {"nonisolated", "nonisolated(unsafe)"}))
        continue;

      // Look through sugared types.
      auto type = field->getType();
      while (true) {
        if (auto *arrayTy = type->getAsArrayTypeUnsafe())
          type = arrayTy->getElementType();
        else if (auto *atomicTy = type->getAs<clang::AtomicType>())
          type = atomicTy->getValueType();
        else
          break;
      }

      const clang::Type *ty = type.getCanonicalType().getTypePtr();
      if (isa<clang::BuiltinType>(ty) || ty->isFunctionPointerType() ||
          ty->isFunctionReferenceType())
        continue;
      if (isa<clang::PointerType, clang::ReferenceType>(ty))
        return CxxSendability::NonSendable;
      if (auto *fieldRecord = ty->getAsRecordDecl()) {
        maybePushToStack(fieldRecord);
        continue;
      }

      // We don't know how to handle this type yet.
      hasUnknown = true;
    }
  }

  return hasUnknown ? CxxSendability::Unknown : CxxSendability::Sendable;
}

void swift::simple_display(llvm::raw_ostream &out,
                           CxxSendabilityDescriptor desc) {
  out << "Computing sendability for '";
  printRecordName(out, desc.decl);
  out << "'";
}

SourceLoc swift::extractNearestSourceLoc(CxxSendabilityDescriptor) {
  return SourceLoc();
}
