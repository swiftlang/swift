//===--- TypeRef.cpp - Swift Type References for Reflection ---------------===//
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
// Implements the structures of type references for property and enum
// case reflection.
//
//===----------------------------------------------------------------------===//

#if SWIFT_ENABLE_REFLECTION

#include "swift/Basic/Range.h"
#include "swift/Demangling/Demangle.h"
#include "swift/RemoteInspection/TypeRef.h"
#include "swift/RemoteInspection/TypeRefBuilder.h"
#include <iostream>

using namespace swift;
using namespace reflection;

#ifdef DEBUG_TYPE_LOWERING
  #define DEBUG_LOG(expr) expr;
#else
  #define DEBUG_LOG(expr)
#endif

class PrintTypeRef : public TypeRefVisitor<PrintTypeRef, void> {
  std::ostream &stream;
  unsigned Indent;

  std::ostream &indent(unsigned Amount) {
    for (unsigned i = 0; i < Amount; ++i)
      stream << " ";
    return stream;
  }

  std::ostream &printHeader(std::string Name) {
    indent(Indent) << "(" << Name;
    return stream;
  }

  std::ostream &printField(std::string name, std::string value) {
    if (!name.empty())
      stream << " " << name << "=" << value;
    else
      stream << " " << value;
    return stream;
  }

  void printRec(const TypeRef *typeRef) {
    stream << "\n";

    Indent += 2;
    visit(typeRef);
    Indent -= 2;
  }

public:
  PrintTypeRef(std::ostream &stream, unsigned Indent)
      : stream(stream), Indent(Indent) {}

  void visitBuiltinTypeRef(const BuiltinTypeRef *B) {
    printHeader("builtin");
    auto demangled = Demangle::demangleTypeAsString(B->getMangledName());
    printField("", demangled);
    stream << ")";
  }

  void visitNominalTypeRef(const NominalTypeRef *N) {
    StringRef mangledName = N->getMangledName();
    if (N->isStruct())
      printHeader("struct");
    else if (N->isEnum())
      printHeader("enum");
    else if (N->isClass())
      printHeader("class");
    else if (N->isProtocol()) {
      printHeader("protocol");
      mangledName = Demangle::dropSwiftManglingPrefix(mangledName);
    } else if (N->isAlias())
      printHeader("alias");
    else
      printHeader("nominal");
    auto demangled = Demangle::demangleTypeAsString(mangledName);
    printField("", demangled);
    if (auto parent = N->getParent())
      printRec(parent);
    stream << ")";
  }

  void visitBoundGenericTypeRef(const BoundGenericTypeRef *BG) {
    if (BG->isStruct())
      printHeader("bound_generic_struct");
    else if (BG->isEnum())
      printHeader("bound_generic_enum");
    else if (BG->isClass())
      printHeader("bound_generic_class");
    else
      printHeader("bound_generic");

    auto demangled = Demangle::demangleTypeAsString(BG->getMangledName());
    printField("", demangled);
    for (auto param : BG->getGenericParams())
      printRec(param);
    if (auto parent = BG->getParent())
      printRec(parent);
    stream << ")";
  }

  void visitTupleTypeRef(const TupleTypeRef *T) {
    printHeader("tuple");

    auto Labels = T->getLabels();
    for (auto NameElement : llvm::zip_first(Labels, T->getElements())) {
      auto Label = std::get<0>(NameElement);
      if (!Label.empty())
        stream << Label << " = ";
      printRec(std::get<1>(NameElement));
    }
    stream << ")";
  }

  void visitPackTypeRef(const PackTypeRef *P) {
    printHeader("pack");

    for (auto Element : P->getElements()) {
      printRec(Element);
    }
    stream << ")";
  }

  void visitPackExpansionTypeRef(const PackExpansionTypeRef *PE) {
    printHeader("pack_expansion");

    Indent += 2;
    stream << "\n";
    printHeader("pattern");
    printRec(PE->getPattern());

    stream << "\n";
    printHeader("count");
    printRec(PE->getCount());

    stream << ")";
    Indent -= 2;
  }

  void visitFunctionTypeRef(const FunctionTypeRef *F) {
    printHeader("function");

    switch (F->getFlags().getConvention()) {
    case FunctionMetadataConvention::Swift:
      break;
    case FunctionMetadataConvention::Block:
      printField("convention", "block");
      break;
    case FunctionMetadataConvention::Thin:
      printField("convention", "thin");
      break;
    case FunctionMetadataConvention::CFunctionPointer:
      printField("convention", "c");
      break;
    }

    switch (F->getDifferentiabilityKind().Value) {
    case FunctionMetadataDifferentiabilityKind::NonDifferentiable:
      break;

    case FunctionMetadataDifferentiabilityKind::Forward:
      printField("differentiable", "forward");
      break;

    case FunctionMetadataDifferentiabilityKind::Reverse:
      printField("differentiable", "reverse");
      break;

    case FunctionMetadataDifferentiabilityKind::Normal:
      printField("differentiable", "normal");
      break;

    case FunctionMetadataDifferentiabilityKind::Linear:
      printField("differentiable", "linear");
      break;
    }

    if (auto globalActor = F->getGlobalActor()) {
      stream << "\n";
      Indent += 2;
      printHeader("global-actor");
      {
        Indent += 2;
        printRec(globalActor);
        stream << ")";
        Indent -= 2;
      }
      Indent += 2;
    }
    if (F->getExtFlags().isIsolatedAny()) {
      printField("isolated", "any");
    }
    if (F->getExtFlags().hasSendingResult()) {
      printField("", "sending-result");
    }
    if (F->getExtFlags().isNonisolatedNonsending()) {
      printField("execution", "caller");
    }
    switch (F->getExtFlags().getExecutionSemantics()) {
    case FunctionMetadataExecutionSemantics::None:
      break;
    case FunctionMetadataExecutionSemantics::AtMostOnce:
      printField("execution-semantics", "at-most-once");
      break;
    case FunctionMetadataExecutionSemantics::Once:
      printField("execution-semantics", "exactly-once");
      break;
    }

    stream << "\n";
    Indent += 2;
    printHeader("parameters");

    auto &parameters = F->getParameters();
    for (const auto &param : parameters) {
      auto flags = param.getFlags();

      if (!flags.isNone()) {
        Indent += 2;
        stream << "\n";
      }

      switch (flags.getOwnership()) {
      case ParameterOwnership::Default:
        /* nothing */
        break;
      case ParameterOwnership::InOut:
        printHeader("inout");
        break;
      case ParameterOwnership::Shared:
        printHeader("shared");
        break;
      case ParameterOwnership::Owned:
        printHeader("owned");
        break;
      }

      if (flags.isIsolated())
        printHeader("isolated");

      if (flags.isVariadic())
        printHeader("variadic");

      if (flags.isSending())
        printHeader("sending");

      printRec(param.getType());

      if (!flags.isNone()) {
        Indent -= 2;
        stream << ")";
      }
    }

    if (parameters.empty())
      stream << ")";

    stream << "\n";
    printHeader("result");
    printRec(F->getResult());
    stream << ")";

    Indent -= 2;
  }

  void visitProtocolCompositionTypeRef(const ProtocolCompositionTypeRef *PC) {
    printHeader("protocol_composition");
    if (PC->hasExplicitAnyObject())
      stream << " any_object";
    if (auto superclass = PC->getSuperclass())
      printRec(superclass);
    for (auto protocol : PC->getProtocols())
      printRec(protocol);
    stream << ")";
  }

  void
  visitConstrainedExistentialTypeRef(const ConstrainedExistentialTypeRef *CET) {
    printHeader("constrained_existential_type");
    printRec(CET->getBase());
    for (auto req : CET->getRequirements())
      visitTypeRefRequirement(req);
    stream << ")";
  }

  void visitSymbolicExtendedExistentialTypeRef(
      const SymbolicExtendedExistentialTypeRef *CET) {
    printHeader("symbolic_extended_existential_type");
    printRec(CET->getProtocol());
    for (auto &arg : CET->getArguments())
      printRec(arg);
    stream << ")";
  }

  void visitMetatypeTypeRef(const MetatypeTypeRef *M) {
    printHeader("metatype");
    if (M->wasAbstract())
      printField("", "was_abstract");
    printRec(M->getInstanceType());
    stream << ")";
  }

  void visitExistentialMetatypeTypeRef(const ExistentialMetatypeTypeRef *EM) {
    printHeader("existential_metatype");
    printRec(EM->getInstanceType());
    stream << ")";
  }

  void
  visitGenericTypeParameterTypeRef(const GenericTypeParameterTypeRef *GTP) {
    printHeader("generic_type_parameter");
    printField("depth", std::to_string(GTP->getDepth()));
    printField("index", std::to_string(GTP->getIndex()));
    stream << ")";
  }

  void visitDependentMemberTypeRef(const DependentMemberTypeRef *DM) {
    printHeader("dependent_member");
    printField("protocol", DM->getProtocol());
    printRec(DM->getBase());
    printField("member", DM->getMember());
    stream << ")";
  }

  void visitForeignClassTypeRef(const ForeignClassTypeRef *F) {
    printHeader("foreign");
    if (!F->getName().empty())
      printField("name", F->getName());
    stream << ")";
  }

  void visitObjCClassTypeRef(const ObjCClassTypeRef *OC) {
    printHeader("objective_c_class");
    if (!OC->getName().empty())
      printField("name", OC->getName());
    stream << ")";
  }

  void visitObjCProtocolTypeRef(const ObjCProtocolTypeRef *OC) {
    printHeader("objective_c_protocol");
    if (!OC->getName().empty())
      printField("name", OC->getName());
    stream << ")";
  }

#define REF_STORAGE(Name, name, ...)                                           \
  void visit##Name##StorageTypeRef(const Name##StorageTypeRef *US) {           \
    printHeader(#name "_storage");                                             \
    printRec(US->getType());                                                   \
    stream << ")";                                                             \
  }
#include "swift/AST/ReferenceStorage.def"

  void visitSILBoxTypeRef(const SILBoxTypeRef *SB) {
    printHeader("sil_box");
    printRec(SB->getBoxedType());
    stream << ")";
  }

  void visitTypeRefRequirement(const TypeRefRequirement &req) {
    printHeader("requirement ");
    switch (req.getKind()) {
    case RequirementKind::SameShape:
      printRec(req.getFirstType());
      stream << ".shape == ";
      printRec(req.getSecondType());
      stream << ".shape";
      break;
    case RequirementKind::Conformance:
    case RequirementKind::Superclass:
      printRec(req.getFirstType());
      stream << " : ";
      printRec(req.getSecondType());
      break;
    case RequirementKind::SameType:
      printRec(req.getFirstType());
      stream << " == ";
      printRec(req.getSecondType());
      break;
    case RequirementKind::Layout:
      stream << "layout requirement";
      break;
    }
    stream << ")";
  }

  void visitSILBoxTypeWithLayoutTypeRef(const SILBoxTypeWithLayoutTypeRef *SB) {
    printHeader("sil_box_with_layout\n");
    Indent += 2;
    printHeader("layout\n");
    Indent += 2;
    for (auto &f : SB->getFields()) {
      printHeader(f.isMutable() ? "var" : "let");
      printRec(f.getType());
      stream << ")";
    }
    Indent -= 2;
    stream << ")\n";
    printHeader("generic_signature\n");
    Indent += 2;
    for (auto &subst : SB->getSubstitutions()) {
      printHeader("substitution");
      printRec(subst.first);
      printRec(subst.second);
      stream << ")";
    }
    Indent -= 2;
    for (auto &req : SB->getRequirements()) {
      visitTypeRefRequirement(req);
    }
    stream << ")";
    stream << ")";
  }

  void visitOpaqueArchetypeTypeRef(const OpaqueArchetypeTypeRef *O) {
    printHeader("opaque_archetype");
    printField("id", O->getID().str());
    printField("description", O->getDescription().str());
    stream << " ordinal " << O->getOrdinal() << " ";
    for (auto argList : O->getArgumentLists()) {
      stream << "\n";
      indent(Indent + 2) << "args: <";
      for (auto arg : argList) {
        printRec(arg);
      }
      stream << ">";
    }
    stream << ")";
  }

  void visitOpaqueTypeRef(const OpaqueTypeRef *O) {
    printHeader("opaque");
    stream << ")";
  }

  void visitIntegerTypeRef(const IntegerTypeRef *I) {
    printHeader("integer");
    printField("value", std::to_string(I->getValue()));
    stream << ")";
  }

  void visitBuiltinFixedArrayTypeRef(const BuiltinFixedArrayTypeRef *BA) {
    printHeader("builtin_fixed_array");
    printRec(BA->getSizeType());
    printRec(BA->getElementType());
    stream << ")";
  }

  void visitBuiltinBorrowTypeRef(const BuiltinBorrowTypeRef *BA) {
    printHeader("builtin_borrow");
    printRec(BA->getReferentType());
    stream << ")";
  }
};

struct TypeRefIsConcrete
  : public TypeRefVisitor<TypeRefIsConcrete, bool> {
  const GenericArgumentMap &Subs;

  TypeRefIsConcrete(const GenericArgumentMap &Subs) : Subs(Subs) {}

  bool visitBuiltinTypeRef(const BuiltinTypeRef *B) {
    return true;
  }

  bool visitNominalTypeRef(const NominalTypeRef *N) {
    if (N->getParent())
      return visit(N->getParent());
    return true;
  }

  bool visitBoundGenericTypeRef(const BoundGenericTypeRef *BG) {
    if (BG->getParent())
      if (!visit(BG->getParent()))
        return false;
    for (auto Param : BG->getGenericParams())
      if (!visit(Param))
        return false;
    return true;
  }

  bool visitTupleTypeRef(const TupleTypeRef *T) {
    for (auto Element : T->getElements()) {
      if (!visit(Element))
        return false;
    }
    return true;
  }

  bool visitPackTypeRef(const PackTypeRef *P) {
    for (auto Element : P->getElements()) {
      if (!visit(Element))
        return false;
    }
    return true;
  }

  bool visitPackExpansionTypeRef(const PackExpansionTypeRef *PE) {
    return false;
  }

  bool visitFunctionTypeRef(const FunctionTypeRef *F) {
    for (const auto &Param : F->getParameters())
      if (!visit(Param.getType()))
        return false;
    return visit(F->getResult());
  }

  bool
  visitProtocolCompositionTypeRef(const ProtocolCompositionTypeRef *PC) {
    for (auto Protocol : PC->getProtocols())
      if (!visit(Protocol))
        return false;
    if (auto Superclass = PC->getSuperclass())
      if (!visit(Superclass))
        return false;
    return true;
  }

  bool
  visitConstrainedExistentialTypeRef(const ConstrainedExistentialTypeRef *CET) {
    return visit(CET->getBase());
  }

  bool visitSymbolicExtendedExistentialTypeRef(
      const SymbolicExtendedExistentialTypeRef *SEET) {
    visit(SEET->getProtocol());
    for (auto &Arg : SEET->getArguments())
      if (!visit(Arg))
        return false;
    return true;
  }

  bool visitMetatypeTypeRef(const MetatypeTypeRef *M) {
    return visit(M->getInstanceType());
  }

  bool
  visitExistentialMetatypeTypeRef(const ExistentialMetatypeTypeRef *EM) {
    return visit(EM->getInstanceType());
  }

  bool
  visitGenericTypeParameterTypeRef(const GenericTypeParameterTypeRef *GTP) {
    return Subs.find({GTP->getDepth(), GTP->getIndex()}) != Subs.end();
  }

  bool
  visitDependentMemberTypeRef(const DependentMemberTypeRef *DM) {
    return visit(DM->getBase());
  }

  bool visitForeignClassTypeRef(const ForeignClassTypeRef *F) {
    return true;
  }

  bool visitObjCClassTypeRef(const ObjCClassTypeRef *OC) {
    return true;
  }

  bool visitObjCProtocolTypeRef(const ObjCProtocolTypeRef *OC) {
    return true;
  }
  
  bool visitOpaqueTypeRef(const OpaqueTypeRef *O) {
    return true;
  }
    
  bool visitOpaqueArchetypeTypeRef(const OpaqueArchetypeTypeRef *O) {
    for (auto Args : O->getArgumentLists()) {
      for (auto *Arg : Args) {
        if (!visit(Arg))
          return false;
      }
    }

    return false;
  }

#define REF_STORAGE(Name, name, ...) \
  bool visit##Name##StorageTypeRef(const Name##StorageTypeRef *US) { \
    return visit(US->getType()); \
  }
#include "swift/AST/ReferenceStorage.def"

  bool visitSILBoxTypeRef(const SILBoxTypeRef *SB) {
    return visit(SB->getBoxedType());
  }

  bool visitSILBoxTypeWithLayoutTypeRef(const SILBoxTypeWithLayoutTypeRef *SB) {
    return true;
  }

  bool visitIntegerTypeRef(const IntegerTypeRef *I) {
    return true;
  }

  bool visitBuiltinFixedArrayTypeRef(const BuiltinFixedArrayTypeRef *BA) {
    return visit(BA->getElementType());
  }

  bool visitBuiltinBorrowTypeRef(const BuiltinBorrowTypeRef *BA) {
    return visit(BA->getReferentType());
  }
};

namespace {

bool typeRefVectorEquals(llvm::ArrayRef<const TypeRef *> lhs,
                          llvm::ArrayRef<const TypeRef *> rhs) {
  if (lhs.size() != rhs.size())
    return false;
  for (size_t i = 0, e = lhs.size(); i != e; ++i)
    if (!TypeRef::deepEquals(lhs[i], rhs[i]))
      return false;
  return true;
}

bool typeRefRequirementEquals(const TypeRefRequirement &lhs,
                               const TypeRefRequirement &rhs) {
  if (lhs.getKind() != rhs.getKind())
    return false;
  if (!TypeRef::deepEquals(lhs.getFirstType(), rhs.getFirstType()))
    return false;
  if (lhs.getKind() == RequirementKind::Layout)
    return lhs.getLayoutConstraint() == rhs.getLayoutConstraint();
  return TypeRef::deepEquals(lhs.getSecondType(), rhs.getSecondType());
}

bool typeRefRequirementsEquals(llvm::ArrayRef<TypeRefRequirement> lhs,
                                llvm::ArrayRef<TypeRefRequirement> rhs) {
  if (lhs.size() != rhs.size())
    return false;
  for (size_t i = 0, e = lhs.size(); i != e; ++i)
    if (!typeRefRequirementEquals(lhs[i], rhs[i]))
      return false;
  return true;
}

/// Structural equality for TypeRefs. The caller (TypeRef::deepEquals) has
/// already checked that lhs and the visited node share a TypeRefKind, so the
/// casts of
/// \c other below are safe.
class TypeRefEquals
    : public TypeRefVisitor<TypeRefEquals, bool, const TypeRef *> {
public:
  bool visitBuiltinTypeRef(const BuiltinTypeRef *B, const TypeRef *other) {
    return B->getMangledName() ==
           cast<BuiltinTypeRef>(other)->getMangledName();
  }

  bool visitNominalTypeRef(const NominalTypeRef *N, const TypeRef *other) {
    auto *Other = cast<NominalTypeRef>(other);
    return N->getMangledName() == Other->getMangledName() &&
           TypeRef::deepEquals(N->getParent(), Other->getParent());
  }

  bool visitBoundGenericTypeRef(const BoundGenericTypeRef *BG,
                                const TypeRef *other) {
    auto *Other = cast<BoundGenericTypeRef>(other);
    return BG->getMangledName() == Other->getMangledName() &&
           TypeRef::deepEquals(BG->getParent(), Other->getParent()) &&
           typeRefVectorEquals(BG->getGenericParams(),
                                Other->getGenericParams());
  }

  bool visitTupleTypeRef(const TupleTypeRef *T, const TypeRef *other) {
    auto *Other = cast<TupleTypeRef>(other);
    return T->getLabels() == Other->getLabels() &&
           typeRefVectorEquals(T->getElements(), Other->getElements());
  }

  bool visitPackTypeRef(const PackTypeRef *P, const TypeRef *other) {
    return typeRefVectorEquals(P->getElements(),
                                cast<PackTypeRef>(other)->getElements());
  }

  bool visitPackExpansionTypeRef(const PackExpansionTypeRef *PE,
                                 const TypeRef *other) {
    auto *Other = cast<PackExpansionTypeRef>(other);
    return TypeRef::deepEquals(PE->getPattern(), Other->getPattern()) &&
           TypeRef::deepEquals(PE->getCount(), Other->getCount());
  }

  bool visitOpaqueArchetypeTypeRef(const OpaqueArchetypeTypeRef *O,
                                   const TypeRef *other) {
    auto *Other = cast<OpaqueArchetypeTypeRef>(other);
    if (O->getID() != Other->getID() ||
        O->getOrdinal() != Other->getOrdinal())
      return false;

    auto lhsLists = O->getArgumentLists();
    auto rhsLists = Other->getArgumentLists();
    if (lhsLists.size() != rhsLists.size())
      return false;
    for (size_t i = 0, e = lhsLists.size(); i != e; ++i)
      if (!typeRefVectorEquals(lhsLists[i], rhsLists[i]))
        return false;
    return true;
  }

  bool visitFunctionTypeRef(const FunctionTypeRef *F, const TypeRef *other) {
    auto *Other = cast<FunctionTypeRef>(other);
    auto lhsParams = F->getParameters();
    auto rhsParams = Other->getParameters();
    if (lhsParams.size() != rhsParams.size())
      return false;
    for (size_t i = 0, e = lhsParams.size(); i != e; ++i) {
      auto &lhsParam = lhsParams[i];
      auto &rhsParam = rhsParams[i];
      if (lhsParam.getLabel() != rhsParam.getLabel() ||
          lhsParam.getFlags() != rhsParam.getFlags() ||
          !TypeRef::deepEquals(lhsParam.getType(), rhsParam.getType()))
        return false;
    }

    return F->getFlags() == Other->getFlags() &&
           F->getExtFlags() == Other->getExtFlags() &&
           F->getDifferentiabilityKind().getIntValue() ==
               Other->getDifferentiabilityKind().getIntValue() &&
           TypeRef::deepEquals(F->getGlobalActor(), Other->getGlobalActor()) &&
           TypeRef::deepEquals(F->getThrownError(), Other->getThrownError());
  }

  bool visitProtocolCompositionTypeRef(const ProtocolCompositionTypeRef *PC,
                                       const TypeRef *other) {
    auto *Other = cast<ProtocolCompositionTypeRef>(other);
    return PC->hasExplicitAnyObject() == Other->hasExplicitAnyObject() &&
           TypeRef::deepEquals(PC->getSuperclass(), Other->getSuperclass()) &&
           typeRefVectorEquals(PC->getProtocols(), Other->getProtocols());
  }

  bool visitConstrainedExistentialTypeRef(
      const ConstrainedExistentialTypeRef *CET, const TypeRef *other) {
    auto *Other = cast<ConstrainedExistentialTypeRef>(other);
    return TypeRef::deepEquals(CET->getBase(), Other->getBase()) &&
           typeRefRequirementsEquals(CET->getRequirements(),
                                      Other->getRequirements());
  }

  bool visitSymbolicExtendedExistentialTypeRef(
      const SymbolicExtendedExistentialTypeRef *SEET, const TypeRef *other) {
    auto *Other = cast<SymbolicExtendedExistentialTypeRef>(other);
    return SEET->getFlags().getIntValue() ==
               Other->getFlags().getIntValue() &&
           TypeRef::deepEquals(SEET->getProtocol(), Other->getProtocol()) &&
           typeRefRequirementsEquals(SEET->getRequirements(),
                                      Other->getRequirements()) &&
           typeRefVectorEquals(SEET->getArguments(),
                                Other->getArguments());
  }

  bool visitMetatypeTypeRef(const MetatypeTypeRef *M, const TypeRef *other) {
    auto *Other = cast<MetatypeTypeRef>(other);
    return M->wasAbstract() == Other->wasAbstract() &&
           TypeRef::deepEquals(M->getInstanceType(), Other->getInstanceType());
  }

  bool visitExistentialMetatypeTypeRef(const ExistentialMetatypeTypeRef *EM,
                                       const TypeRef *other) {
    return TypeRef::deepEquals(
        EM->getInstanceType(),
        cast<ExistentialMetatypeTypeRef>(other)->getInstanceType());
  }

  bool
  visitGenericTypeParameterTypeRef(const GenericTypeParameterTypeRef *GTP,
                                   const TypeRef *other) {
    auto *Other = cast<GenericTypeParameterTypeRef>(other);
    return GTP->getDepth() == Other->getDepth() &&
           GTP->getIndex() == Other->getIndex();
  }

  bool visitDependentMemberTypeRef(const DependentMemberTypeRef *DM,
                                   const TypeRef *other) {
    auto *Other = cast<DependentMemberTypeRef>(other);
    return DM->getMember() == Other->getMember() &&
           DM->getProtocol() == Other->getProtocol() &&
           TypeRef::deepEquals(DM->getBase(), Other->getBase());
  }

  bool visitForeignClassTypeRef(const ForeignClassTypeRef *F,
                                const TypeRef *other) {
    return F->getName() == cast<ForeignClassTypeRef>(other)->getName();
  }

  bool visitObjCClassTypeRef(const ObjCClassTypeRef *OC,
                             const TypeRef *other) {
    return OC->getName() == cast<ObjCClassTypeRef>(other)->getName();
  }

  bool visitObjCProtocolTypeRef(const ObjCProtocolTypeRef *OC,
                                const TypeRef *other) {
    return OC->getName() == cast<ObjCProtocolTypeRef>(other)->getName();
  }

  bool visitOpaqueTypeRef(const OpaqueTypeRef *O, const TypeRef *other) {
    return true;
  }

#define REF_STORAGE(Name, name, ...)                                         \
  bool visit##Name##StorageTypeRef(const Name##StorageTypeRef *US,           \
                                   const TypeRef *other) {                    \
    return TypeRef::deepEquals(                                              \
        US->getType(), cast<Name##StorageTypeRef>(other)->getType());        \
  }
#include "swift/AST/ReferenceStorage.def"

  bool visitSILBoxTypeRef(const SILBoxTypeRef *SB, const TypeRef *other) {
    return TypeRef::deepEquals(SB->getBoxedType(),
                               cast<SILBoxTypeRef>(other)->getBoxedType());
  }

  bool visitSILBoxTypeWithLayoutTypeRef(const SILBoxTypeWithLayoutTypeRef *SB,
                                        const TypeRef *other) {
    auto *Other = cast<SILBoxTypeWithLayoutTypeRef>(other);

    auto lhsFields = SB->getFields();
    auto rhsFields = Other->getFields();
    if (lhsFields.size() != rhsFields.size())
      return false;
    for (size_t i = 0, e = lhsFields.size(); i != e; ++i)
      if (lhsFields[i].isMutable() != rhsFields[i].isMutable() ||
          !TypeRef::deepEquals(lhsFields[i].getType(),
                               rhsFields[i].getType()))
        return false;

    auto lhsSubs = SB->getSubstitutions();
    auto rhsSubs = Other->getSubstitutions();
    if (lhsSubs.size() != rhsSubs.size())
      return false;
    for (size_t i = 0, e = lhsSubs.size(); i != e; ++i)
      if (!TypeRef::deepEquals(lhsSubs[i].first, rhsSubs[i].first) ||
          !TypeRef::deepEquals(lhsSubs[i].second, rhsSubs[i].second))
        return false;

    return typeRefRequirementsEquals(SB->getRequirements(),
                                      Other->getRequirements());
  }

  bool visitIntegerTypeRef(const IntegerTypeRef *I, const TypeRef *other) {
    return I->getValue() == cast<IntegerTypeRef>(other)->getValue();
  }

  bool visitBuiltinFixedArrayTypeRef(const BuiltinFixedArrayTypeRef *BA,
                                     const TypeRef *other) {
    auto *Other = cast<BuiltinFixedArrayTypeRef>(other);
    return TypeRef::deepEquals(BA->getSizeType(), Other->getSizeType()) &&
           TypeRef::deepEquals(BA->getElementType(), Other->getElementType());
  }

  bool visitBuiltinBorrowTypeRef(const BuiltinBorrowTypeRef *BA,
                                 const TypeRef *other) {
    return TypeRef::deepEquals(
        BA->getReferentType(),
        cast<BuiltinBorrowTypeRef>(other)->getReferentType());
  }
};

} // end anonymous namespace

const OpaqueTypeRef *
OpaqueTypeRef::Singleton = new OpaqueTypeRef();

const OpaqueTypeRef *OpaqueTypeRef::get() {
  return Singleton;
}

void TypeRef::dump() const { dump(std::cerr); }

void TypeRef::dump(std::ostream &stream, unsigned Indent) const {
  PrintTypeRef(stream, Indent).visit(this);
  stream << "\n";
}

class DemanglingForTypeRef
    : public TypeRefVisitor<DemanglingForTypeRef, Demangle::NodePointer> {
  Demangle::Demangler &Dem;

  /// Demangle a type and dive into the outermost Type node.
  Demangle::NodePointer demangleAndUnwrapType(llvm::StringRef mangledName) {
    auto node = Dem.demangleType(mangledName);
    if (node && node->getKind() == Node::Kind::Type && node->getNumChildren())
      node = node->getFirstChild();
    return node;
  }

  /// Produce the node to install as a nominal's context when swapping in the
  /// richer parent stored on the TypeRef.
  Demangle::NodePointer
  substituteParentIntoContext(Demangle::NodePointer originalContext,
                              Demangle::NodePointer parentNode) {
    switch (originalContext->getKind()) {
    case Node::Kind::Extension: {
      // For a type nested in an extension vs a type nested in a parent type
      // directly, the mangling trees looks like this:
      //
      //   Class                                    Class
      //     Extension                                Structure
      //       Module: ModExt           vs.             Module: ModBase
      //       Structure                                Identifier: Outer
      //         Module: ModBase                      Identifier: Inner
      //         Identifier: Outer
      //     Identifier: Inner
      //
      if (originalContext->getNumChildren() < 2 ||
          originalContext->getNumChildren() > 3) {
        assert(false && "Extension node should have 2 or 3 children.");
        return nullptr;
      }
      originalContext->replaceChild(1, parentNode);
      return originalContext;
    }
    case Node::Kind::Protocol: {
      // Nominal members of a protocol are mangled with a BoundGenericProtocol
      // wrapping the protocol, where the generic argument slot holds the
      // relevant Self type (see the matching comment in TypeDecoder's
      // BoundGenericProtocol case). For example, accessing the typealias A from
      // protocol P through a conforming type S produces:
      //
      //   protocol P { typealias A = ... }
      //   struct S : P {}
      //   let x: S.A = ...
      //
      //   BoundGenericProtocol
      //   |
      //   --> Protocol: P
      //   |
      //   --> TypeList:
      //       |
      //       --> Structure: S
      auto bgp = Dem.createNode(Node::Kind::BoundGenericProtocol);
      auto typeProto = Dem.createNode(Node::Kind::Type);
      typeProto->addChild(originalContext, Dem);
      bgp->addChild(typeProto, Dem);

      auto typeList = Dem.createNode(Node::Kind::TypeList);
      auto typeSelf = Dem.createNode(Node::Kind::Type);
      typeSelf->addChild(parentNode, Dem);
      typeList->addChild(typeSelf, Dem);
      bgp->addChild(typeList, Dem);
      return bgp;
    }
    default:
      return parentNode;
    }
  }

public:
  DemanglingForTypeRef(Demangle::Demangler &Dem) : Dem(Dem) {}

  /// Add \p child to \p parent, propagating failure instead of crashing:
  /// returns false when \p child is null. Demangling a TypeRef reconstructed
  /// from a remote process can fail on any subterm (corrupt, truncated, or
  /// newer-version metadata), and Node::addChild asserts and aborts on a null
  /// child. Callers should return null when this returns false.
  bool tryAddChild(Demangle::NodePointer parent, Demangle::NodePointer child) {
    if (!child)
      return false;
    parent->addChild(child, Dem);
    return true;
  }

  Demangle::NodePointer visit(const TypeRef *typeRef) {
    auto node = TypeRefVisitor<DemanglingForTypeRef,
                                Demangle::NodePointer>::visit(typeRef);
    if (!node)
      return nullptr;

    // Wrap all nodes in a Type node, as consumers generally expect.
    auto typeNode = Dem.createNode(Node::Kind::Type);
    typeNode->addChild(node, Dem);
    return typeNode;
  }

  Demangle::NodePointer visitBuiltinTypeRef(const BuiltinTypeRef *B) {
    return demangleAndUnwrapType(B->getMangledName());
  }

  Demangle::NodePointer visitNominalTypeRef(const NominalTypeRef *N) {
    auto node = demangleAndUnwrapType(N->getMangledName());
    if (!node || node->getNumChildren() != 2)
      return node;

    auto parent = N->getParent();
    if (!parent)
      return node;

    // Swap in the richer parent that is stored in the NominalTypeRef
    // instead of what is encoded in the mangled name. The mangled name's
    // context has been "unspecialized" by NodeBuilder.
    auto parentNode = visit(parent);
    if (!parentNode)
      return node;
    if (parentNode->getKind() == Node::Kind::Type &&
        parentNode->getNumChildren())
      parentNode = parentNode->getFirstChild();

    auto originalContext = node->getChild(0);
    auto contextualizedNode = Dem.createNode(node->getKind());
    auto newContext = substituteParentIntoContext(originalContext, parentNode);
    if (!newContext)
      return nullptr;

    contextualizedNode->addChild(newContext, Dem);
    contextualizedNode->addChild(node->getChild(1), Dem);
    return contextualizedNode;
  }

  Demangle::NodePointer
  visitBoundGenericTypeRef(const BoundGenericTypeRef *BG) {
    Node::Kind genericNodeKind;
    if (BG->isStruct()) {
      genericNodeKind = Node::Kind::BoundGenericStructure;
    } else if (BG->isEnum()) {
      genericNodeKind = Node::Kind::BoundGenericEnum;
    } else if (BG->isClass()) {
      genericNodeKind = Node::Kind::BoundGenericClass;
    } else {
      genericNodeKind = Node::Kind::BoundGenericOtherNominalType;
    }
    auto unspecializedType = Dem.demangleType(BG->getMangledName());
    if (!unspecializedType)
      return nullptr;

    auto genericArgsList = Dem.createNode(Node::Kind::TypeList);
    for (auto param : BG->getGenericParams()) {
      auto paramNode = visit(param);
      if (!paramNode)
        return nullptr;
      genericArgsList->addChild(paramNode, Dem);
    }

    auto genericNode = Dem.createNode(genericNodeKind);
    genericNode->addChild(unspecializedType, Dem);
    genericNode->addChild(genericArgsList, Dem);

    auto parent = BG->getParent();
    if (!parent)
      return genericNode;

    auto parentNode = visit(parent);
    if (!parentNode || !parentNode->hasChildren() ||
        parentNode->getKind() != Node::Kind::Type ||
        !unspecializedType->hasChildren())
      return genericNode;

    // Peel off the "Type" node.
    parentNode = parentNode->getFirstChild();

    auto nominalNode = unspecializedType->getFirstChild();

    if (nominalNode->getNumChildren() != 2)
      return genericNode;

    // Save identifier for reinsertion later, we have to remove it
    // so we can insert the parent node as the first child.
    auto identifierNode = nominalNode->getLastChild();
    auto originalContext = nominalNode->getFirstChild();

    // Remove all children.
    nominalNode->removeChildAt(1);
    nominalNode->removeChildAt(0);

    auto newContext = substituteParentIntoContext(originalContext, parentNode);
    if (!newContext)
      return nullptr;
    nominalNode->addChild(newContext, Dem);
    nominalNode->addChild(identifierNode, Dem);

    return genericNode;
  }

  Demangle::NodePointer visitTupleTypeRef(const TupleTypeRef *T) {
    auto tuple = Dem.createNode(Node::Kind::Tuple);

    auto Labels = T->getLabels();
    for (auto LabelElement : llvm::zip(Labels, T->getElements())) {
      auto tupleElt = Dem.createNode(Node::Kind::TupleElement);
      auto Label = std::get<0>(LabelElement);
      if (!Label.empty()) {
        auto name = Dem.createNode(Node::Kind::TupleElementName, Label);
        tupleElt->addChild(name, Dem);
      }
      if (!tryAddChild(tupleElt, visit(std::get<1>(LabelElement))))
        return nullptr;
      tuple->addChild(tupleElt, Dem);
    }
    return tuple;
  }

  Demangle::NodePointer visitPackTypeRef(const PackTypeRef *P) {
    auto pack = Dem.createNode(Node::Kind::Pack);
    for (auto Element : P->getElements())
      if (!tryAddChild(pack, visit(Element)))
        return nullptr;
    return pack;
  }

  Demangle::NodePointer visitPackExpansionTypeRef(const PackExpansionTypeRef *PE) {
    auto expansion = Dem.createNode(Node::Kind::PackExpansion);
    if (!tryAddChild(expansion, visit(PE->getPattern())) ||
        !tryAddChild(expansion, visit(PE->getCount())))
      return nullptr;
    return expansion;
  }

  Demangle::NodePointer visitFunctionTypeRef(const FunctionTypeRef *F) {
    Node::Kind kind;
    switch (F->getFlags().getConvention()) {
    case FunctionMetadataConvention::Swift:
      kind = !F->getFlags().isEscaping() ? Node::Kind::NoEscapeFunctionType
                                         : Node::Kind::FunctionType;
      break;
    case FunctionMetadataConvention::Block:
      kind = Node::Kind::ObjCBlock;
      break;
    case FunctionMetadataConvention::Thin:
      kind = Node::Kind::ThinFunctionType;
      break;
    case FunctionMetadataConvention::CFunctionPointer:
      kind = Node::Kind::CFunctionPointer;
      break;
    }

    llvm::SmallVector<std::pair<NodePointer, bool>, 8> inputs;
    for (const auto &param : F->getParameters()) {
      auto flags = param.getFlags();
      auto input = visit(param.getType());
      if (!input)
        return nullptr;

      auto wrapInput = [&](Node::Kind kind) {
        auto parent = Dem.createNode(kind);
        parent->addChild(input, Dem);
        input = parent;
      };
      if (flags.isNoDerivative()) {
        wrapInput(Node::Kind::NoDerivative);
      }
      switch (flags.getOwnership()) {
      case ParameterOwnership::Default:
        /* nothing */
        break;
      case ParameterOwnership::InOut:
        wrapInput(Node::Kind::InOut);
        break;
      case ParameterOwnership::Shared:
        wrapInput(Node::Kind::Shared);
        break;
      case ParameterOwnership::Owned:
        wrapInput(Node::Kind::Owned);
        break;
      }
      if (flags.isIsolated()) {
        wrapInput(Node::Kind::Isolated);
      }
      if (flags.isSending()) {
        wrapInput(Node::Kind::Sending);
      }

      inputs.push_back({input, flags.isVariadic()});
    }
    NodePointer totalInput = nullptr;
    // FIXME: this is copy&paste from Demangle.cpp
    switch (inputs.size()) {
    case 1: {
      auto singleParam = inputs.front();

      // If the sole unlabeled parameter has a non-tuple type, encode
      // the parameter list as a single type.
      if (!singleParam.second) {
        auto singleType = singleParam.first;
        if (singleType->getKind() == Node::Kind::Type)
          singleType = singleType->getFirstChild();
        if (singleType->getKind() != Node::Kind::Tuple) {
          totalInput = singleParam.first;
          break;
        }
      }

      // Otherwise it requires a tuple wrapper.
      SWIFT_FALLTHROUGH;
    }

    // This covers both none and multiple parameters.
    default:
      auto tuple = Dem.createNode(Node::Kind::Tuple);
      for (auto &input : inputs) {
        NodePointer eltType;
        bool isVariadic;
        std::tie(eltType, isVariadic) = input;

        // Tuple element := variadic-marker label? type
        auto tupleElt = Dem.createNode(Node::Kind::TupleElement);

        if (isVariadic)
          tupleElt->addChild(Dem.createNode(Node::Kind::VariadicMarker), Dem);

        if (eltType->getKind() == Node::Kind::Type) {
          tupleElt->addChild(eltType, Dem);
        } else {
          auto type = Dem.createNode(Node::Kind::Type);
          type->addChild(eltType, Dem);
          tupleElt->addChild(type, Dem);
        }

        tuple->addChild(tupleElt, Dem);
      }
      totalInput = tuple;
      break;
    }

    NodePointer parameters = Dem.createNode(Node::Kind::ArgumentTuple);
    NodePointer paramType = Dem.createNode(Node::Kind::Type);

    paramType->addChild(totalInput, Dem);
    parameters->addChild(paramType, Dem);

    NodePointer resultTy = visit(F->getResult());
    if (!resultTy)
      return nullptr;
    NodePointer result = Dem.createNode(Node::Kind::ReturnType);
    result->addChild(resultTy, Dem);

    auto funcNode = Dem.createNode(kind);

    // This needs to use the same order as the demangler.

    // TODO: the C function type would go here

    if (F->getFlags().getConvention() == FunctionMetadataConvention::Swift) {
      if (auto semanticsKind = getExecutionSemanticsNodeKind(
              F->getExtFlags().getExecutionSemantics())) {
        auto node = Dem.createNode(*semanticsKind);
        funcNode->addChild(node, Dem);
      }
    }

    if (F->getExtFlags().hasSendingResult()) {
      auto node = Dem.createNode(Node::Kind::SendingResultFunctionType);
      funcNode->addChild(node, Dem);
    }

    if (auto globalActor = F->getGlobalActor()) {
      auto node = Dem.createNode(Node::Kind::GlobalActorFunctionType);
      auto globalActorNode = visit(globalActor);
      if (!globalActorNode)
        return nullptr;
      node->addChild(globalActorNode, Dem);
      funcNode->addChild(node, Dem);
    } else if (F->getExtFlags().isIsolatedAny()) {
      auto node = Dem.createNode(Node::Kind::IsolatedAnyFunctionType);
      funcNode->addChild(node, Dem);
    } else if (F->getExtFlags().isNonisolatedNonsending()) {
      auto node = Dem.createNode(Node::Kind::NonIsolatedCallerFunctionType);
      funcNode->addChild(node, Dem);
    }

    if (F->getFlags().isDifferentiable()) {
      MangledDifferentiabilityKind mangledKind;
      switch (F->getDifferentiabilityKind().Value) {
#define CASE(X) case FunctionMetadataDifferentiabilityKind::X: \
        mangledKind = MangledDifferentiabilityKind::X; break;

      CASE(NonDifferentiable)
      CASE(Forward)
      CASE(Reverse)
      CASE(Normal)
      CASE(Linear)
#undef CASE
      }

      funcNode->addChild(
          Dem.createNode(
            Node::Kind::DifferentiableFunctionType,
            (Node::IndexType)mangledKind),
          Dem);
    }

    if (F->getFlags().isThrowing()) {
      if (auto thrownError = F->getThrownError()) {
        auto node = Dem.createNode(Node::Kind::TypedThrowsAnnotation);
        auto thrownErrorNode = visit(thrownError);
        if (!thrownErrorNode)
          return nullptr;
        node->addChild(thrownErrorNode, Dem);
        funcNode->addChild(node, Dem);
      } else {
        funcNode->addChild(Dem.createNode(Node::Kind::ThrowsAnnotation), Dem);
      }
    }

    if (F->getFlags().isSendable()) {
      funcNode->addChild(
          Dem.createNode(Node::Kind::ConcurrentFunctionType), Dem);
    }
    if (F->getFlags().isAsync())
      funcNode->addChild(Dem.createNode(Node::Kind::AsyncAnnotation), Dem);
    funcNode->addChild(parameters, Dem);
    funcNode->addChild(result, Dem);
    return funcNode;
  }

  Demangle::NodePointer
  visitProtocolCompositionTypeRef(const ProtocolCompositionTypeRef *PC) {
    auto type_list = Dem.createNode(Node::Kind::TypeList);
    for (auto protocol : PC->getProtocols())
      if (!tryAddChild(type_list, visit(protocol)))
        return nullptr;

    auto proto_list = Dem.createNode(Node::Kind::ProtocolList);
    proto_list->addChild(type_list, Dem);

    auto node = proto_list;
    if (auto superclass = PC->getSuperclass()) {
      node = Dem.createNode(Node::Kind::ProtocolListWithClass);
      node->addChild(proto_list, Dem);
      if (!tryAddChild(node, visit(superclass)))
        return nullptr;
    } else if (PC->hasExplicitAnyObject()) {
      node = Dem.createNode(Node::Kind::ProtocolListWithAnyObject);
      node->addChild(proto_list, Dem);
    }
    return node;
  }

  Demangle::NodePointer
  visitConstrainedExistentialTypeRef(const ConstrainedExistentialTypeRef *CET) {
    auto node = Dem.createNode(Node::Kind::ConstrainedExistential);
    if (!tryAddChild(node, visit(CET->getBase())))
      return nullptr;
    auto constraintList =
        Dem.createNode(Node::Kind::ConstrainedExistentialRequirementList);
    for (auto req : CET->getRequirements()) {
      // Some requirement kinds are not represented; skip them rather than
      // failing the whole demangling.
      if (auto reqNode = visitTypeRefRequirement(req))
        constraintList->addChild(reqNode, Dem);
    }
    node->addChild(constraintList, Dem);
    return node;
  }

  Demangle::NodePointer visitSymbolicExtendedExistentialTypeRef(
      const SymbolicExtendedExistentialTypeRef *SEET) {
    auto node = Dem.createNode(Node::Kind::ConstrainedExistential);
    if (!tryAddChild(node, visit(SEET->getProtocol())))
      return nullptr;
    auto constraintList =
        Dem.createNode(Node::Kind::ConstrainedExistentialRequirementList);
    for (auto req : SEET->getRequirements()) {
      // Some requirement kinds are not represented; skip them rather than
      // failing the whole demangling.
      if (auto reqNode = visitTypeRefRequirement(req))
        constraintList->addChild(reqNode, Dem);
    }
    node->addChild(constraintList, Dem);
    // FIXME: This is lossy. We're dropping the Arguments here.
    return node;
  }

  Demangle::NodePointer visitMetatypeTypeRef(const MetatypeTypeRef *M) {
    auto node = Dem.createNode(Node::Kind::Metatype);
    // FIXME: This is lossy. @objc_metatype is also abstract.
    auto repr = Dem.createNode(Node::Kind::MetatypeRepresentation,
                               M->wasAbstract() ? "@thick" : "@thin");
    node->addChild(repr, Dem);
    if (!tryAddChild(node, visit(M->getInstanceType())))
      return nullptr;
    return node;
  }

  Demangle::NodePointer
  visitExistentialMetatypeTypeRef(const ExistentialMetatypeTypeRef *EM) {
    auto node = Dem.createNode(Node::Kind::Metatype);
    if (!tryAddChild(node, visit(EM->getInstanceType())))
      return nullptr;
    return node;
  }

  Demangle::NodePointer
  visitGenericTypeParameterTypeRef(const GenericTypeParameterTypeRef *GTP) {
    auto node = Dem.createNode(Node::Kind::DependentGenericParamType);
    node->addChild(Dem.createNode(Node::Kind::Index, GTP->getDepth()), Dem);
    node->addChild(Dem.createNode(Node::Kind::Index, GTP->getIndex()), Dem);
    return node;
  }

  Demangle::NodePointer
  visitDependentMemberTypeRef(const DependentMemberTypeRef *DM) {

    auto node = Dem.createNode(Node::Kind::DependentMemberType);
    auto Base = visit(DM->getBase());
    if (!Base)
      return nullptr;
    node->addChild(Base, Dem);

    auto MemberId = Dem.createNode(Node::Kind::Identifier, DM->getMember());

    auto MangledProtocol = DM->getProtocol();
    if (MangledProtocol.empty()) {
      // If there's no protocol, add the Member as an Identifier node
      node->addChild(MemberId, Dem);
    } else {
      // Otherwise, build up a DependentAssociatedTR node with
      // the member Identifier and protocol
      auto AssocTy = Dem.createNode(Node::Kind::DependentAssociatedTypeRef);
      AssocTy->addChild(MemberId, Dem);
      auto Proto = Dem.demangleType(MangledProtocol);
      if (!Proto || Proto->getKind() != Node::Kind::Type)
        return nullptr;
      AssocTy->addChild(Proto, Dem);
      node->addChild(AssocTy, Dem);
    }
    return node;
  }

  Demangle::NodePointer visitForeignClassTypeRef(const ForeignClassTypeRef *F) {
    return demangleAndUnwrapType(F->getName());
  }

  Demangle::NodePointer visitObjCClassTypeRef(const ObjCClassTypeRef *OC) {
    auto module = Dem.createNode(Node::Kind::Module, MANGLING_MODULE_OBJC);
    auto node = Dem.createNode(Node::Kind::Class);
    node->addChild(module, Dem);
    node->addChild(Dem.createNode(Node::Kind::Identifier, OC->getName()), Dem);
    return node;
  }

  Demangle::NodePointer
  visitObjCProtocolTypeRef(const ObjCProtocolTypeRef *OC) {
    auto module = Dem.createNode(Node::Kind::Module, MANGLING_MODULE_OBJC);
    auto node = Dem.createNode(Node::Kind::Protocol);
    node->addChild(module, Dem);
    node->addChild(Dem.createNode(Node::Kind::Identifier, OC->getName()), Dem);
    return node;
  }

#define REF_STORAGE(Name, name, ...)                                           \
  Demangle::NodePointer visit##Name##StorageTypeRef(                           \
      const Name##StorageTypeRef *US) {                                        \
    auto node = Dem.createNode(Node::Kind::Name);                              \
    if (!tryAddChild(node, visit(US->getType())))                             \
      return nullptr;                                                          \
    return node;                                                               \
  }
#include "swift/AST/ReferenceStorage.def"

  Demangle::NodePointer visitSILBoxTypeRef(const SILBoxTypeRef *SB) {
    auto node = Dem.createNode(Node::Kind::SILBoxType);
    if (!tryAddChild(node, visit(SB->getBoxedType())))
      return nullptr;
    return node;
  }

  Demangle::NodePointer visitTypeRefRequirement(const TypeRefRequirement &req) {
    switch (req.getKind()) {
    case RequirementKind::SameShape: {
      // Not implemented.
      return nullptr;
    }
    case RequirementKind::Conformance: {
      auto r = Dem.createNode(Node::Kind::DependentGenericConformanceRequirement);
      if (!tryAddChild(r, visit(req.getFirstType())) ||
          !tryAddChild(r, visit(req.getSecondType())))
        return nullptr;
      return r;
    }
    case RequirementKind::Superclass: {
      auto r = Dem.createNode(Node::Kind::DependentGenericConformanceRequirement);
      if (!tryAddChild(r, visit(req.getFirstType())) ||
          !tryAddChild(r, visit(req.getSecondType())))
        return nullptr;
      return r;
    }
    case RequirementKind::SameType: {
      auto r = Dem.createNode(Node::Kind::DependentGenericSameTypeRequirement);
      if (!tryAddChild(r, visit(req.getFirstType())) ||
          !tryAddChild(r, visit(req.getSecondType())))
        return nullptr;
      return r;
    }
    case RequirementKind::Layout:
      // Not implemented.
      return nullptr;
    }
    llvm_unreachable("covered switch");
  }

  Demangle::NodePointer
  visitSILBoxTypeWithLayoutTypeRef(const SILBoxTypeWithLayoutTypeRef *SB) {
    auto node = Dem.createNode(Node::Kind::SILBoxTypeWithLayout);
    auto layout = Dem.createNode(Node::Kind::SILBoxLayout);
    for (auto &f : SB->getFields()) {
      auto field =
          Dem.createNode(f.isMutable() ? Node::Kind::SILBoxMutableField
                                       : Node::Kind::SILBoxImmutableField);
      if (!tryAddChild(field, visit(f.getType())))
        return nullptr;
      layout->addChild(field, Dem);
    }
    node->addChild(layout, Dem);

    auto signature = Dem.createNode(Node::Kind::DependentGenericSignature);
    auto addCount = [&](unsigned count) {
      signature->addChild(
          Dem.createNode(Node::Kind::DependentGenericParamCount, count), Dem);
    };
    unsigned depth = 0;
    unsigned index = 0;
    for (auto &s : SB->getSubstitutions())
      if (auto *param = dyn_cast<GenericTypeParameterTypeRef>(s.first)) {
        while (param->getDepth() > depth) {
          addCount(index);
          ++depth, index = 0;
        }
        assert(index == param->getIndex() && "generic params out of order");
        ++index;
      }
    for (auto &req : SB->getRequirements()) {
      auto *r = visitTypeRefRequirement(req);
      if (!r)
        continue;
      signature->addChild(r, Dem);
    }
    node->addChild(signature, Dem);
    auto list = Dem.createNode(Node::Kind::TypeList);
    for (auto &subst : SB->getSubstitutions())
      if (!tryAddChild(list, visit(subst.second)))
        return nullptr;
    node->addChild(list, Dem);
    return node;
  }

  Demangle::NodePointer visitOpaqueTypeRef(const OpaqueTypeRef *O) {
    return Dem.createNode(Node::Kind::OpaqueType);
  }
      
  Demangle::NodePointer visitOpaqueArchetypeTypeRef(const OpaqueArchetypeTypeRef *O) {
    auto decl = Dem.demangleType(O->getID());
    if (!decl)
      return nullptr;
    
    auto index = Dem.createNode(Node::Kind::Index, O->getOrdinal());
    
    auto argNodeLists = Dem.createNode(Node::Kind::TypeList);
    for (auto argList : O->getArgumentLists()) {
      auto argNodeList = Dem.createNode(Node::Kind::TypeList);
      
      for (auto arg : argList) {
        auto argNode = visit(arg);
        if (!argNode)
          return nullptr;
        
        argNodeList->addChild(argNode, Dem);
      }
      
      argNodeLists->addChild(argNodeList, Dem);
    }
    
    auto node = Dem.createNode(Node::Kind::OpaqueType);
    node->addChild(decl, Dem);
    node->addChild(index, Dem);
    node->addChild(argNodeLists, Dem);
    
    return node;
  }

  Demangle::NodePointer createInteger(intptr_t value) {
    if (value >= 0) {
      return Dem.createNode(Node::Kind::Integer, value);
    } else {
      return Dem.createNode(Node::Kind::NegativeInteger, value);
    }
  }

  Demangle::NodePointer visitIntegerTypeRef(const IntegerTypeRef *I) {
    return createInteger(I->getValue());
  }

  Demangle::NodePointer visitBuiltinFixedArrayTypeRef(const BuiltinFixedArrayTypeRef *BA) {
    auto ba = Dem.createNode(Node::Kind::BuiltinFixedArray);

    if (!tryAddChild(ba, visit(BA->getSizeType())) ||
        !tryAddChild(ba, visit(BA->getElementType())))
      return nullptr;

    return ba;
  }
  Demangle::NodePointer visitBuiltinBorrowTypeRef(const BuiltinBorrowTypeRef *BA) {
    auto ba = Dem.createNode(Node::Kind::BuiltinBorrow);

    if (!tryAddChild(ba, visit(BA->getReferentType())))
      return nullptr;

    return ba;
  }
};

Demangle::NodePointer TypeRef::getDemangling(Demangle::Demangler &Dem) const {
  return DemanglingForTypeRef(Dem).visit(this);
}

std::optional<std::string> TypeRef::mangle(Demangle::Demangler &Dem,
                                           Mangle::ManglingFlavor Flavor) const {
  NodePointer node = getDemangling(Dem);
  if (!node)
    return {};

  // The mangled tree stored in this typeref implicitly assumes the type and
  // global mangling, so add those back in.
  auto typeMangling = Dem.createNode(Node::Kind::TypeMangling);
  typeMangling->addChild(node, Dem);
  auto global = Dem.createNode(Node::Kind::Global);
  global->addChild(node, Dem);

  auto mangling = mangleNode(global, Flavor);
  if (!mangling.isSuccess())
    return {};
  return mangling.result();
}

bool TypeRef::isConcrete() const {
  GenericArgumentMap Subs;
  return TypeRefIsConcrete(Subs).visit(this);
}

bool TypeRef::deepEquals(const TypeRef &Other) const {
  if (this == &Other)
    return true;
  if (getKind() != Other.getKind())
    return false;
  return TypeRefEquals().visit(this, &Other);
}

bool TypeRef::deepEquals(const TypeRef *lhs, const TypeRef *rhs) {
  if (lhs == rhs)
    return true;
  if (!lhs || !rhs)
    return false;
  return lhs->deepEquals(*rhs);
}

bool TypeRef::isConcreteAfterSubstitutions(
    const GenericArgumentMap &Subs) const {
  return TypeRefIsConcrete(Subs).visit(this);
}

unsigned NominalTypeTrait::getDepth() const {
  if (auto P = Parent) {
    switch (P->getKind()) {
    case TypeRefKind::Nominal:
      return cast<NominalTypeRef>(P)->getDepth();
    case TypeRefKind::BoundGeneric:
      return 1 + cast<BoundGenericTypeRef>(P)->getDepth();
    default:
      break;
    }
  }
  return 0;
}

std::optional<GenericArgumentMap> TypeRef::getSubstMap() const {
  GenericArgumentMap Substitutions;
  switch (getKind()) {
    case TypeRefKind::Nominal: {
      auto Nom = cast<NominalTypeRef>(this);
      if (auto Parent = Nom->getParent())
        return Parent->getSubstMap();
      return GenericArgumentMap();
    }
    case TypeRefKind::BoundGeneric: {
      auto BG = cast<BoundGenericTypeRef>(this);
      auto Depth = BG->getDepth();
      unsigned Index = 0;
      for (auto Param : BG->getGenericParams()) {
        if (!Param->isConcrete())
          return std::nullopt;
        Substitutions.insert({{Depth, Index++}, Param});
      }
      if (auto Parent = BG->getParent()) {
        auto ParentSubs = Parent->getSubstMap();
        if (!ParentSubs)
          return std::nullopt;
        Substitutions.insert(ParentSubs->begin(), ParentSubs->end());
      }
      break;
    }
    default:
      break;
  }
  return Substitutions;
}

bool NominalTypeTrait::isStruct() const {
  return Demangle::isStruct(MangledName);
}

bool NominalTypeTrait::isEnum() const { return Demangle::isEnum(MangledName); }

bool NominalTypeTrait::isClass() const {
  return Demangle::isClass(MangledName);
}

bool NominalTypeTrait::isProtocol() const {
  return Demangle::isProtocol(MangledName);
}

bool NominalTypeTrait::isAlias() const {
  return Demangle::isAlias(MangledName);
}

/// Visitor class to set the WasAbstract flag of any MetatypeTypeRefs
/// contained in the given type.
class ThickenMetatype
  : public TypeRefVisitor<ThickenMetatype, const TypeRef *> {
  TypeRefBuilder &Builder;
public:
  using TypeRefVisitor<ThickenMetatype, const TypeRef *>::visit;

  ThickenMetatype(TypeRefBuilder &Builder) : Builder(Builder) {}

  const TypeRef *visitBuiltinTypeRef(const BuiltinTypeRef *B) {
    return B;
  }

  const TypeRef *visitNominalTypeRef(const NominalTypeRef *N) {
    return N;
  }

  const TypeRef *visitBoundGenericTypeRef(const BoundGenericTypeRef *BG) {
    std::vector<const TypeRef *> GenericParams;
    for (auto Param : BG->getGenericParams())
      GenericParams.push_back(visit(Param));
    auto parent = BG->getParent();
    if (parent) {
      parent = ThickenMetatype(Builder).visit(parent);
    }
    return BoundGenericTypeRef::create(Builder, BG->getMangledName(),
                                       GenericParams, parent);
  }

  const TypeRef *visitTupleTypeRef(const TupleTypeRef *T) {
    std::vector<const TypeRef *> Elements;
    for (auto Element : T->getElements())
      Elements.push_back(visit(Element));
    auto Labels = T->getLabels();
    return TupleTypeRef::create(Builder, Elements, Labels);
  }

  const TypeRef *visitPackTypeRef(const PackTypeRef *P) {
    std::vector<const TypeRef *> Elements;
    for (auto Element : P->getElements())
      Elements.push_back(visit(Element));
    return PackTypeRef::create(Builder, Elements);
  }

  const TypeRef *visitPackExpansionTypeRef(const PackExpansionTypeRef *PE) {
    auto *Pattern = visit(PE->getPattern());
    auto *Count = visit(PE->getCount());
    return PackExpansionTypeRef::create(Builder, Pattern, Count);
  }

  const TypeRef *visitFunctionTypeRef(const FunctionTypeRef *F) {
    std::vector<remote::FunctionParam<const TypeRef *>> SubstitutedParams;
    for (const auto &Param : F->getParameters()) {
      auto typeRef = Param.getType();
      SubstitutedParams.push_back(Param.withType(visit(typeRef)));
    }

    const TypeRef *globalActorType = nullptr;
    if (F->getGlobalActor())
      globalActorType = visit(F->getGlobalActor());

    auto extFlags = F->getExtFlags();

    const TypeRef *thrownErrorType = nullptr;
    if (F->getThrownError()) {
      thrownErrorType = visit(F->getThrownError());
      // FIXME: fold Never and any Error to their canonical representation?
    }

    auto SubstitutedResult = visit(F->getResult());

    return FunctionTypeRef::create(Builder, SubstitutedParams,
                                   SubstitutedResult, F->getFlags(), extFlags,
                                   F->getDifferentiabilityKind(),
                                   globalActorType, thrownErrorType);
  }

  const TypeRef *
  visitProtocolCompositionTypeRef(const ProtocolCompositionTypeRef *PC) {
    return PC;
  }

  const TypeRef *
  visitConstrainedExistentialTypeRef(const ConstrainedExistentialTypeRef *CET) {
    return ConstrainedExistentialTypeRef::create(Builder, CET->getBase(),
                                                 CET->getRequirements());
  }

  const TypeRef *visitSymbolicExtendedExistentialTypeRef(
      const SymbolicExtendedExistentialTypeRef *SEET) {
    return SEET;
  }

  const TypeRef *visitMetatypeTypeRef(const MetatypeTypeRef *M) {
    return MetatypeTypeRef::create(Builder, visit(M->getInstanceType()),
                                   /*WasAbstract=*/true);
  }

  const TypeRef *
  visitExistentialMetatypeTypeRef(const ExistentialMetatypeTypeRef *EM) {
    return EM;
  }

  const TypeRef *
  visitGenericTypeParameterTypeRef(const GenericTypeParameterTypeRef *GTP) {
    return GTP;
  }

  const TypeRef *visitDependentMemberTypeRef(const DependentMemberTypeRef *DM) {
    return DM;
  }

  const TypeRef *visitForeignClassTypeRef(const ForeignClassTypeRef *F) {
    return F;
  }

  const TypeRef *visitObjCClassTypeRef(const ObjCClassTypeRef *OC) {
    return OC;
  }

  const TypeRef *visitObjCProtocolTypeRef(const ObjCProtocolTypeRef *OP) {
    return OP;
  }

#define REF_STORAGE(Name, name, ...) \
  const TypeRef *visit##Name##StorageTypeRef(const Name##StorageTypeRef *US) { \
    return US; \
  }
#include "swift/AST/ReferenceStorage.def"

  const TypeRef *visitSILBoxTypeRef(const SILBoxTypeRef *SB) {
    return SILBoxTypeRef::create(Builder, visit(SB->getBoxedType()));
  }

  const TypeRef *
  visitSILBoxTypeWithLayoutTypeRef(const SILBoxTypeWithLayoutTypeRef *SB) {
    return SB;
  }

  const TypeRef *visitOpaqueTypeRef(const OpaqueTypeRef *O) {
    return O;
  }

  const TypeRef *visitOpaqueArchetypeTypeRef(const OpaqueArchetypeTypeRef *O) {
    return O;
  }

  const TypeRef *visitIntegerTypeRef(const IntegerTypeRef *I) {
    return I;
  }

  const TypeRef *visitBuiltinFixedArrayTypeRef(const BuiltinFixedArrayTypeRef *BA) {
    return BuiltinFixedArrayTypeRef::create(Builder, visit(BA->getSizeType()),
                                            visit(BA->getElementType()));
  }

  const TypeRef *visitBuiltinBorrowTypeRef(const BuiltinBorrowTypeRef *BA) {
    return BuiltinBorrowTypeRef::create(Builder, visit(BA->getReferentType()));
  }
};

static const TypeRef *
thickenMetatypes(TypeRefBuilder &Builder, const TypeRef *TR) {
  return ThickenMetatype(Builder).visit(TR);
}

/// Returns true if the metatype of \p InstanceTR has an empty representation no
/// matter how its type parameters are substituted. Like HasSingletonMetatype in
/// SIL type lowering, only a type parameter, or a metatype of one, can have a
/// non-empty representation that substitution must preserve. The metatype of a
/// class is also non-empty, but TypeConverter handles it independently of the
/// representation recorded in the MetatypeTypeRef.
static bool
hasSubstitutionIndependentSingletonMetatype(const TypeRef *InstanceTR) {
  if (isa<GenericTypeParameterTypeRef>(InstanceTR) ||
      isa<DependentMemberTypeRef>(InstanceTR))
    return false;
  if (auto *Metatype = dyn_cast<MetatypeTypeRef>(InstanceTR))
    return hasSubstitutionIndependentSingletonMetatype(
        Metatype->getInstanceType());
  return true;
}

class TypeRefSubstitution
  : public TypeRefVisitor<TypeRefSubstitution, const TypeRef *> {
  TypeRefBuilder &Builder;
  GenericArgumentMap Substitutions;

  std::vector<unsigned> ActivePackExpansions;

  /// Simplified variant of InFlightSubstitution::expandPackExpansionShape()
  /// that only implements the case where the replacement packs are concrete,
  /// that is, they do not contain more pack expansions. This will always be
  /// true here, because even more generally, our "substitution maps" do not
  /// contain type parameters.
  template<typename Fn>
  bool expandPackExpansion(const PackExpansionTypeRef *origExpansion,
                           Fn handleComponent) {
    // Substitute the shape using the baseline substitutions, not the
    // current elementwise projections.
    auto *substShape = origExpansion->getCount()->subst(Builder, Substitutions);

    auto *substPackShape = dyn_cast<PackTypeRef>(substShape);
    if (!substPackShape) {
      DEBUG_LOG(fprintf(stderr, "Replacement for pack must be another pack"));
      return false;
    }

    ActivePackExpansions.push_back(0);
    for (auto *substShapeElt : substPackShape->getElements()) {
      if (isa<PackExpansionTypeRef>(substShapeElt)) {
        DEBUG_LOG(fprintf(stderr, "Replacement pack cannot contain further expansions"));
        return false;
      }

      auto *origPattern = origExpansion->getPattern();
      auto *substElt = visit(origPattern);
      handleComponent(substElt);

      ++ActivePackExpansions.back();
    }
    ActivePackExpansions.pop_back();
    return true;
  }

public:
  using TypeRefVisitor<TypeRefSubstitution, const TypeRef *>::visit;

  TypeRefSubstitution(TypeRefBuilder &Builder, GenericArgumentMap Substitutions)
      : Builder(Builder), Substitutions(Substitutions) {}

  const TypeRef *visitBuiltinTypeRef(const BuiltinTypeRef *B) {
    return B;
  }

  const TypeRef *visitNominalTypeRef(const NominalTypeRef *N) {
    if (N->getParent())
      return NominalTypeRef::create(Builder, N->getMangledName(),
                                    visit(N->getParent()));
    return N;
  }

  const TypeRef *visitBoundGenericTypeRef(const BoundGenericTypeRef *BG) {
    auto *Parent = BG->getParent();
    if (Parent != nullptr)
      Parent = visit(Parent);
    std::vector<const TypeRef *> GenericParams;
    for (auto Param : BG->getGenericParams())
      GenericParams.push_back(visit(Param));
    return BoundGenericTypeRef::create(Builder, BG->getMangledName(),
                                       GenericParams, Parent);
  }

  const TypeRef *visitTupleTypeRef(const TupleTypeRef *T) {
    std::vector<std::string> Labels;
    std::vector<const TypeRef *> Elements;
    for (auto NameElement : llvm::zip_first(T->getLabels(), T->getElements())) {
      auto *Element = std::get<1>(NameElement);
      if (auto *PE = dyn_cast<PackExpansionTypeRef>(Element)) {
        bool result = expandPackExpansion(PE, [&](const TypeRef *substElt) {
          Labels.push_back(std::get<0>(NameElement));
          Elements.push_back(substElt);
        });
        if (!result)
          return T;
      } else {
        Labels.push_back(std::get<0>(NameElement));
        Elements.push_back(visit(Element));
      }
    }

    // Unwrap one-element tuples.
    if (Elements.size() == 1 && Labels[0].empty() &&
        !isa<PackExpansionTypeRef>(Elements[0])) {
      return Elements[0];
    }

    return TupleTypeRef::create(Builder, Elements, Labels);
  }

  const TypeRef *visitPackTypeRef(const PackTypeRef *P) {
    std::vector<const TypeRef *> Elements;
    for (auto Element : P->getElements()) {
      if (auto *PE = dyn_cast<PackExpansionTypeRef>(Element)) {
        bool result = expandPackExpansion(PE, [&](const TypeRef *substElt) {
          Elements.push_back(substElt);
        });
        if (!result)
          return P;
      } else {
        Elements.push_back(visit(Element));
      }
    }
    return PackTypeRef::create(Builder, Elements);
  }

  const TypeRef *visitPackExpansionTypeRef(const PackExpansionTypeRef *PE) {
    DEBUG_LOG(fprintf(stderr, "Cannot have pack expansion type here: "); PE->dump());
    return nullptr;
  }

  const TypeRef *visitFunctionTypeRef(const FunctionTypeRef *F) {
    std::vector<remote::FunctionParam<const TypeRef *>> SubstitutedParams;
    for (const auto &Param : F->getParameters()) {
      auto *TR = Param.getType();
      if (auto *PE = dyn_cast<PackExpansionTypeRef>(TR)) {
        bool result = expandPackExpansion(PE, [&](const TypeRef *substElt) {
          SubstitutedParams.push_back(Param.withType(visit(substElt)));
        });
        if (!result)
          return F;
      } else {
        SubstitutedParams.push_back(Param.withType(visit(TR)));
      }
    }

    auto SubstitutedResult = visit(F->getResult());

    auto flags = F->getFlags();
    auto extFlags = F->getExtFlags();

    const TypeRef *globalActorType = nullptr;
    if (F->getGlobalActor())
      globalActorType = visit(F->getGlobalActor());

    const TypeRef *thrownErrorType = nullptr;
    if (F->getThrownError()) {
      thrownErrorType = visit(F->getThrownError());
      // FIXME: fold Never / any Error to their canonical representations?
    }

    return FunctionTypeRef::create(Builder, SubstitutedParams,
                                   SubstitutedResult, flags, extFlags,
                                   F->getDifferentiabilityKind(),
                                   globalActorType, thrownErrorType);
  }

  const TypeRef *
  visitProtocolCompositionTypeRef(const ProtocolCompositionTypeRef *PC) {
    // Visit every member of the composition. The protocols are either
    // NominalTypeRef or ObjCProtocolTypeRef and substituting them is a no-op,
    // but visit them anyway so this visitor stays exhaustive.
    std::vector<const TypeRef *> Protocols;
    for (auto *Protocol : PC->getProtocols())
      Protocols.push_back(visit(Protocol));

    // The "superclass" of a protocol composition is its class bound
    // (the `C` in `(C & P)`), not a parent class in an inheritance chain.
    const TypeRef *Superclass = nullptr;
    if (PC->getSuperclass())
      Superclass = visit(PC->getSuperclass());

    return ProtocolCompositionTypeRef::create(Builder, Protocols, Superclass,
                                              PC->hasExplicitAnyObject());
  }

  const TypeRef *visitMetatypeTypeRef(const MetatypeTypeRef *M) {
    // If the metatype's instance type does not contain any type parameters,
    // substitution does not alter anything, and the empty representation
    // can still be used.
    if (M->isConcrete())
      return M;

    // When substituting a concrete type into a type parameter that is the
    // metatype's instance type, (eg; T.Type, T := C), we must represent the
    // metatype at runtime as a value, even if the metatype naturally has an
    // empty representation. Other metatypes, like Box<T>.Type, keep the empty
    // representation the compiler chose for the unsubstituted type.
    bool WasAbstract =
        M->wasAbstract() ||
        !hasSubstitutionIndependentSingletonMetatype(M->getInstanceType());
    return MetatypeTypeRef::create(Builder, visit(M->getInstanceType()),
                                   WasAbstract);
  }

  const TypeRef *
  visitExistentialMetatypeTypeRef(const ExistentialMetatypeTypeRef *EM) {
    // Existential metatypes do not contain type parameters.
    assert(EM->getInstanceType()->isConcrete());
    return EM;
  }

  std::optional<TypeRefRequirement>
  visitTypeRefRequirement(const TypeRefRequirement &req) {
    auto newFirst = visit(req.getFirstType());
    if (!newFirst)
      return std::nullopt;

    switch (req.getKind()) {
    case RequirementKind::SameShape:
    case RequirementKind::Conformance:
    case RequirementKind::Superclass:
    case RequirementKind::SameType: {
      auto newSecond = visit(req.getFirstType());
      if (!newSecond)
        return std::nullopt;
      return TypeRefRequirement(req.getKind(), newFirst, newSecond);
    }
    case RequirementKind::Layout:
      return TypeRefRequirement(req.getKind(), newFirst,
                                req.getLayoutConstraint());
    }

    llvm_unreachable("Unhandled RequirementKind in switch.");
  }

  const TypeRef *
  visitConstrainedExistentialTypeRef(const ConstrainedExistentialTypeRef *CET) {
    auto *Base = cast<ProtocolCompositionTypeRef>(visit(CET->getBase()));
    std::vector<TypeRefRequirement> constraints;
    for (auto Req : CET->getRequirements()) {
      auto substReq = visitTypeRefRequirement(Req);
      if (!substReq)
        continue;
      constraints.emplace_back(*substReq);
    }
    return ConstrainedExistentialTypeRef::create(Builder, Base, constraints);
  }

  const TypeRef *visitSymbolicExtendedExistentialTypeRef(
      const SymbolicExtendedExistentialTypeRef *SEET) {
    std::vector<TypeRefRequirement> reqs;
    for (auto &req : SEET->getRequirements()) {
      auto substReq = visitTypeRefRequirement(req);
      if (!substReq)
        continue;
      reqs.emplace_back(*substReq);
    }

    std::vector<const TypeRef *> args;
    for (auto *arg : SEET->getArguments()) {
      auto *substArg = visit(arg);
      if (!substArg)
        return nullptr;
      args.push_back(substArg);
    }
    return SymbolicExtendedExistentialTypeRef::create(
        Builder, SEET->getProtocol(), reqs, args, SEET->getFlags());
  }

  const TypeRef *
  visitGenericTypeParameterTypeRef(const GenericTypeParameterTypeRef *GTP) {
    auto found = Substitutions.find({GTP->getDepth(), GTP->getIndex()});
    if (found == Substitutions.end())
      return GTP;

    auto substType = found->second;
    assert(substType->isConcrete());

    if (!ActivePackExpansions.empty()) {
      auto *P = dyn_cast<PackTypeRef>(substType);
      if (!P) {
        DEBUG_LOG(fprintf(stderr, "Replacement for pack is not a pack: "); P->dump());
        return nullptr;
      }

      unsigned index = ActivePackExpansions.back();
      if (index >= P->getElements().size()) {
        DEBUG_LOG(fprintf(stderr, "Packs with wrong shape: "); P->dump());
        return nullptr;
      }

      substType = P->getElements()[index];
    }

    // When substituting a concrete type containing a metatype into a
    // type parameter, (eg: T, T := C.Type), we must also represent
    // the metatype as a value.
    return thickenMetatypes(Builder, substType);
  }

  const TypeRef *visitDependentMemberTypeRef(const DependentMemberTypeRef *DM) {
    // Substitute type parameters in the base type to get a fully concrete
    // type.
    auto SubstBase = visit(DM->getBase());

    const TypeRef *TypeWitness = nullptr;

    while (TypeWitness == nullptr) {
      auto &Member = DM->getMember();
      const auto &Protocol = DM->getProtocol();

      // Get the original type of the witness from the conformance.
      if (auto *Nominal = dyn_cast<NominalTypeRef>(SubstBase)) {
        TypeWitness = Builder.lookupTypeWitness(Nominal->getMangledName(),
                                                Member, Protocol);
      } else if (auto *BG = dyn_cast<BoundGenericTypeRef>(SubstBase)) {
        TypeWitness = Builder.lookupTypeWitness(BG->getMangledName(),
                                                Member, Protocol);
      }

      if (TypeWitness != nullptr)
        break;

      // If we didn't find the member type, check the superclass.
      auto *Superclass = Builder.lookupSuperclass(SubstBase);
      if (Superclass == nullptr)
        break;

      SubstBase = Superclass;
    }

    auto Protocol = std::make_pair(DM->getProtocol(), false);

    // We didn't find the member type, so return something to let the
    // caller know we're dealing with incomplete metadata.
    if (TypeWitness == nullptr)
      return Builder.createDependentMemberType(DM->getMember(),
                                               SubstBase,
                                               Protocol);

    // Likewise if we can't get the substitution map.
    auto SubstMap = SubstBase->getSubstMap();
    if (!SubstMap)
      return Builder.createDependentMemberType(DM->getMember(),
                                               SubstBase,
                                               Protocol);

    // Apply base type substitutions to get the fully-substituted nested type.
    auto *Subst = TypeWitness->subst(Builder, *SubstMap);

    // Same as above.
    return thickenMetatypes(Builder, Subst);
  }

  const TypeRef *visitForeignClassTypeRef(const ForeignClassTypeRef *F) {
    return F;
  }

  const TypeRef *visitObjCClassTypeRef(const ObjCClassTypeRef *OC) {
    return OC;
  }

  const TypeRef *visitObjCProtocolTypeRef(const ObjCProtocolTypeRef *OP) {
    return OP;
  }

#define REF_STORAGE(Name, name, ...) \
  const TypeRef *visit##Name##StorageTypeRef(const Name##StorageTypeRef *US) { \
    return Name##StorageTypeRef::create(Builder, visit(US->getType())); \
  }
#include "swift/AST/ReferenceStorage.def"

  const TypeRef *visitSILBoxTypeRef(const SILBoxTypeRef *SB) {
    return SILBoxTypeRef::create(Builder, visit(SB->getBoxedType()));
  }

  const TypeRef *
  visitSILBoxTypeWithLayoutTypeRef(const SILBoxTypeWithLayoutTypeRef *SB) {
    return SB;
  }

  const TypeRef *visitOpaqueTypeRef(const OpaqueTypeRef *O) { return O; }

  const TypeRef *visitOpaqueArchetypeTypeRef(const OpaqueArchetypeTypeRef *O) {
    std::vector<const TypeRef *> newArgsBuffer;
    for (auto argList : O->getArgumentLists()) {
      for (auto arg : argList) {
        newArgsBuffer.push_back(visit(arg));
      }
    }

    std::vector<llvm::ArrayRef<const TypeRef *>> newArgLists;

    return OpaqueArchetypeTypeRef::create(Builder, O->getID(), O->getDescription(),
                                          O->getOrdinal(),
                                          newArgLists);
  }

  const TypeRef *visitIntegerTypeRef(const IntegerTypeRef *I) {
    return I;
  }

  const TypeRef *visitBuiltinFixedArrayTypeRef(const BuiltinFixedArrayTypeRef *BA) {
    return BuiltinFixedArrayTypeRef::create(Builder, visit(BA->getSizeType()),
                                            visit(BA->getElementType()));
  }

  const TypeRef *visitBuiltinBorrowTypeRef(const BuiltinBorrowTypeRef *BA) {
    return BuiltinBorrowTypeRef::create(Builder, visit(BA->getReferentType()));
  }
};

const TypeRef *TypeRef::subst(TypeRefBuilder &Builder,
                              const GenericArgumentMap &Subs) const {
  return TypeRefSubstitution(Builder, Subs).visit(this);
}

bool TypeRef::deriveSubstitutions(GenericArgumentMap &Subs,
                                  const TypeRef *OrigTR,
                                  const TypeRef *SubstTR) {

  // Walk into parent types of concrete nominal types.
  if (auto *O = dyn_cast<NominalTypeRef>(OrigTR)) {
    if (auto *S = dyn_cast<NominalTypeRef>(SubstTR)) {
      if (!!O->getParent() != !!S->getParent() ||
          O->getMangledName() != S->getMangledName())
        return false;

      if (O->getParent() &&
          !deriveSubstitutions(Subs,
                               O->getParent(),
                               S->getParent()))
        return false;

      return true;
    }
  }

  // Decompose arguments of bound generic types in parallel.
  if (auto *O = dyn_cast<BoundGenericTypeRef>(OrigTR)) {
    if (auto *S = dyn_cast<BoundGenericTypeRef>(SubstTR)) {
      if (!!O->getParent() != !!S->getParent() ||
          O->getMangledName() != S->getMangledName() ||
          O->getGenericParams().size() != S->getGenericParams().size())
        return false;

      if (O->getParent() &&
          !deriveSubstitutions(Subs,
                               O->getParent(),
                               S->getParent()))
        return false;

      for (unsigned i = 0, e = O->getGenericParams().size(); i < e; ++i) {
        if (!deriveSubstitutions(Subs,
                                 O->getGenericParams()[i],
                                 S->getGenericParams()[i]))
          return false;
      }

      return true;
    }
  }

  // Decompose tuple element types in parallel.
  if (auto *O = dyn_cast<TupleTypeRef>(OrigTR)) {
    if (auto *S = dyn_cast<TupleTypeRef>(SubstTR)) {
      if (O->getElements().size() != S->getElements().size())
        return false;

      for (unsigned i = 0, e = O->getElements().size(); i < e; ++i) {
        if (!deriveSubstitutions(Subs,
                                 O->getElements()[i],
                                 S->getElements()[i]))
          return false;
      }

      return true;
    }
  }

  // Decompose parameter and result types in parallel.
  if (auto *O = dyn_cast<FunctionTypeRef>(OrigTR)) {
    if (auto *S = dyn_cast<FunctionTypeRef>(SubstTR)) {
      auto oParams = O->getParameters();
      auto sParams = S->getParameters();

      if (oParams.size() != sParams.size())
        return false;

      for (auto index : indices(oParams)) {
        if (!deriveSubstitutions(Subs, oParams[index].getType(),
                                 sParams[index].getType()))
          return false;
      }

      if (!deriveSubstitutions(Subs,
                               O->getResult(),
                               S->getResult()))
        return false;

      return true;
    }
  }

  // Walk down into the instance type.
  if (auto *O = dyn_cast<MetatypeTypeRef>(OrigTR)) {
    if (auto *S = dyn_cast<MetatypeTypeRef>(SubstTR)) {

      if (!deriveSubstitutions(Subs,
                               O->getInstanceType(),
                               S->getInstanceType()))
        return false;

      return true;
    }
  }

  // Walk down into the referent storage type.
  if (auto *O = dyn_cast<ReferenceStorageTypeRef>(OrigTR)) {
    if (auto *S = dyn_cast<ReferenceStorageTypeRef>(SubstTR)) {

      if (O->getKind() != S->getKind())
        return false;

      if (!deriveSubstitutions(Subs,
                               O->getType(),
                               S->getType()))
        return false;

      return true;
    }
  }

  if (isa<DependentMemberTypeRef>(OrigTR)) {
    // FIXME: Do some validation here?
    return true;
  }

  // If the original type is a generic type parameter, just make
  // sure the substituted type matches anything we've already
  // seen.
  if (auto *O = dyn_cast<GenericTypeParameterTypeRef>(OrigTR)) {
    DepthAndIndex key = {O->getDepth(), O->getIndex()};
    auto found = Subs.find(key);
    if (found == Subs.end()) {
      Subs[key] = SubstTR;
      return true;
    }

    return (found->second == SubstTR);
  }

  // Anything else must be concrete and the two types must match
  // exactly.
  return (OrigTR == SubstTR);
}

#endif
