//===--- ClangClassTemplateNamePrinter.cpp --------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2023 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "ClangClassTemplateNamePrinter.h"
#include "ImporterImpl.h"
#include "swift/ClangImporter/ClangImporter.h"
#include "swift/ClangImporter/ClangImporterRequests.h"
#include "clang/AST/TemplateArgumentVisitor.h"
#include "clang/AST/TypeVisitor.h"

using namespace swift;
using namespace swift::importer;

namespace {

struct TemplateInstantiationNamePrinter
    : clang::TypeVisitor<TemplateInstantiationNamePrinter, std::string> {
  NameImporter *nameImporter;
  ImportNameVersion version;

  TemplateInstantiationNamePrinter(NameImporter *nameImporter,
                                   ImportNameVersion version)
      : nameImporter(nameImporter), version(version) {}

  std::string VisitType(const clang::Type *type) {
    // Print "_" as a fallback if we couldn't emit a more meaningful type name.
    return "_";
  }

  std::string VisitBuiltinType(const clang::BuiltinType *type) {
    switch (type->getKind()) {
    case clang::BuiltinType::Void:
      return "Void";
    case clang::BuiltinType::NullPtr:
      return "__cxxNullPtrT";
    default:
      break;
    }

    if (std::optional<StringRef> swiftName = getBuiltinTypeSwiftName(type))
      return swiftName->str();

    return VisitType(type);
  }

  void emitWithCVQualifiers(llvm::raw_svector_ostream &buffer,
                            clang::QualType type) {
    StringRef lifetime;
    switch (type.getObjCLifetime()) {
    case clang::Qualifiers::OCL_None:
    case clang::Qualifiers::OCL_Strong:
      break;
    case clang::Qualifiers::OCL_ExplicitNone:
      lifetime = "__cxxUnsafeUnretained<";
      break;
    case clang::Qualifiers::OCL_Weak:
      lifetime = "__cxxWeak<";
      break;
    case clang::Qualifiers::OCL_Autoreleasing:
      lifetime = "__cxxAutoreleasing<";
      break;
    }

    if (type.isConstQualified())
      buffer << "__cxxConst<";
    if (type.isVolatileQualified())
      buffer << "__cxxVolatile<";
    buffer << lifetime;

    buffer << Visit(type.getTypePtr());

    if (!lifetime.empty())
      buffer << ">";
    if (type.isVolatileQualified())
      buffer << ">";
    if (type.isConstQualified())
      buffer << ">";
  }

  void emitQualifiedName(const clang::NamedDecl *namedDecl,
                          llvm::raw_svector_ostream &buffer) {
    SmallVector<DeclName, 2> qualifiedNameComponents;
    auto unqualifiedName = nameImporter->importName(namedDecl, version);
    qualifiedNameComponents.push_back(unqualifiedName.getDeclName());
    const clang::DeclContext *parentCtx =
        unqualifiedName.getEffectiveContext().getAsDeclContext();
    while (parentCtx) {
      if (auto namedParentDecl = dyn_cast<clang::NamedDecl>(parentCtx)) {
        // If this component of the fully-qualified name is a decl that is
        // imported into Swift, remember its name.
        auto componentName = nameImporter->importName(namedParentDecl, version);
        qualifiedNameComponents.push_back(componentName.getDeclName());
        parentCtx = componentName.getEffectiveContext().getAsDeclContext();
      } else {
        // If this component is not imported into Swift, skip it.
        parentCtx = parentCtx->getParent();
      }
    }

    llvm::interleave(
        llvm::reverse(qualifiedNameComponents),
        [&](const DeclName &each) { each.print(buffer); },
        [&]() { buffer << "."; });
  }

  std::string VisitTagType(const clang::TagType *type) {
    auto tagDecl = type->getAsTagDecl();
    if (auto namedArg = dyn_cast_or_null<clang::NamedDecl>(tagDecl)) {
      if (auto typeDefDecl = tagDecl->getTypedefNameForAnonDecl())
        namedArg = typeDefDecl;
      llvm::SmallString<128> storage;
      llvm::raw_svector_ostream buffer(storage);
      emitQualifiedName(namedArg, buffer);
      return buffer.str().str();
    }
    return "_";
  }

  std::string VisitReferenceType(const clang::ReferenceType *type) {
    llvm::SmallString<128> storage;
    llvm::raw_svector_ostream buffer(storage);
    if (type->isLValueReferenceType()) {
      buffer << "__cxxLRef<";
    } else {
      buffer << "__cxxRRef<";
    }

    emitWithCVQualifiers(buffer, type->getPointeeType());

    buffer << ">";
    return buffer.str().str();
  }

  std::string VisitPointerType(const clang::PointerType *type) {
    clang::QualType pointee = type->getPointeeType();
    std::string pointeeResult = Visit(pointee.getTypePtr());

    // If this is a pointer to foreign reference type, we should not wrap
    // it in Unsafe(Mutable)?Pointer, since it will be imported as a class
    // in Swift.
    //
    // Use the uncached FRT info API here, because NamePrinter is used during
    // PCM building (via NameImporter), which means pointee->getAsRecordDecl()
    // might live in a transient clang::ASTContext (from a module-building
    // Clang sub-instance). Caching that pointer can lead to faulty cache hits.
    bool isReferenceType = false;
    if (auto *rd = pointee->getAsRecordDecl())
      isReferenceType = getUncachedForeignReferenceTypeInfo(rd).isReference();

    llvm::SmallString<128> storage;
    llvm::raw_svector_ostream buffer(storage);

    if (pointee.isVolatileQualified())
      buffer << "__cxxVolatile<";

    if (!isReferenceType) {
      buffer << (pointee.isConstQualified() ? "UnsafePointer<"
                                            : "UnsafeMutablePointer<");
      buffer << pointeeResult;
      buffer << '>';
    } else {
      if (pointee.isConstQualified())
        buffer << "__cxxConst<";
      buffer << pointeeResult;
      if (pointee.isConstQualified())
        buffer << ">";
    }

    if (pointee.isVolatileQualified())
      buffer << ">";

    return buffer.str().str();
  }

  std::string printFunctionType(const clang::FunctionProtoType *type,
                                StringRef attributes) {
    llvm::SmallString<128> storage;
    llvm::raw_svector_ostream buffer(storage);

    auto methodQuals = type->getMethodQuals();
    auto refQualifier = type->getRefQualifier();
    bool isNoexcept = type->isNothrow();

    if (isNoexcept)
      buffer << "__cxxNoexcept<";
    if (methodQuals.hasConst())
      buffer << "__cxxConstMethod<";
    if (methodQuals.hasVolatile())
      buffer << "__cxxVolatileMethod<";
    if (refQualifier == clang::RQ_LValue)
      buffer << "__cxxLRefMethod<";
    if (refQualifier == clang::RQ_RValue)
      buffer << "__cxxRRefMethod<";

    buffer << "(" << attributes << "(";
    llvm::interleaveComma(type->getParamTypes(), buffer,
                          [&](const clang::QualType &paramType) {
                            buffer << Visit(paramType.getTypePtr());
                          });
    if (type->isVariadic())
      buffer << (type->getNumParams() ? ", " : "") << "CVarArg...";
    buffer << ") -> ";
    buffer << Visit(type->getReturnType().getTypePtr());
    buffer << ")";

    if (refQualifier != clang::RQ_None)
      buffer << ">";
    if (methodQuals.hasVolatile())
      buffer << ">";
    if (methodQuals.hasConst())
      buffer << ">";
    if (isNoexcept)
      buffer << ">";

    return buffer.str().str();
  }

  std::string VisitFunctionProtoType(const clang::FunctionProtoType *type) {
    return printFunctionType(type, "");
  }

  std::string VisitBlockPointerType(const clang::BlockPointerType *type) {
    if (auto fnType =
            type->getPointeeType()->getAs<clang::FunctionProtoType>())
      return printFunctionType(fnType, "@convention(block) ");
    return VisitType(type);
  }

  std::string VisitMemberPointerType(const clang::MemberPointerType *type) {
    llvm::SmallString<128> storage;
    llvm::raw_svector_ostream buffer(storage);

    buffer << "__cxxMemberPtr<";
    if (auto cls = type->getQualifier().getAsRecordDecl())
      emitQualifiedName(cls->getDefinitionOrSelf(), buffer);
    else
      buffer << "_";
    buffer << ", ";

    emitWithCVQualifiers(buffer, type->getPointeeType());

    buffer << ">";
    return buffer.str().str();
  }

  std::string VisitAtomicType(const clang::AtomicType *type) {
    llvm::SmallString<128> storage;
    llvm::raw_svector_ostream buffer(storage);
    buffer << "Atomic<";
    emitWithCVQualifiers(buffer, type->getValueType());
    buffer << ">";
    return buffer.str().str();
  }

  void emitProtocolComposition(ArrayRef<clang::ObjCProtocolDecl *> protocols,
                               llvm::raw_svector_ostream &buffer) {
    llvm::interleave(
        protocols,
        [&](const clang::ObjCProtocolDecl *proto) {
          emitQualifiedName(proto, buffer);
        },
        [&] { buffer << " & "; });
  }

  void emitObjCObjectPointer(const clang::ObjCObjectType *type,
                             llvm::raw_svector_ostream &buffer) {
    if (type->isKindOfType())
      buffer << "__cxxKindOf<";

    auto protocols = type->getProtocols();

    if (type->isObjCId() || type->isObjCQualifiedId()) {
      if (protocols.empty()) {
        buffer << "AnyObject";
      } else {
        buffer << "any ";
        emitProtocolComposition(protocols, buffer);
      }
    } else if (type->isObjCClass() || type->isObjCQualifiedClass()) {
      if (protocols.empty()) {
        buffer << "AnyClass";
      } else {
        buffer << "any ";
        if (protocols.size() > 1)
          buffer << "(";
        emitProtocolComposition(protocols, buffer);
        if (protocols.size() > 1)
          buffer << ")";
        buffer << ".Type";
      }
    } else if (auto interface = type->getInterface()) {
      emitQualifiedName(interface, buffer);

      auto typeArgs = type->getTypeArgs();
      if (!typeArgs.empty()) {
        buffer << "<";
        llvm::interleaveComma(typeArgs, buffer, [&](clang::QualType typeArg) {
          emitWithCVQualifiers(buffer, typeArg);
        });
        buffer << ">";
      }
      if (!protocols.empty()) {
        buffer << " & ";
        emitProtocolComposition(protocols, buffer);
      }
    } else {
      buffer << "_";
    }

    if (type->isKindOfType())
      buffer << ">";
  }

  std::string
  VisitObjCObjectPointerType(const clang::ObjCObjectPointerType *type) {
    llvm::SmallString<128> storage;
    llvm::raw_svector_ostream buffer(storage);

    clang::QualType pointee = type->getPointeeType();
    if (pointee.isConstQualified())
      buffer << "__cxxConst<";
    if (pointee.isVolatileQualified())
      buffer << "__cxxVolatile<";

    emitObjCObjectPointer(type->getObjectType(), buffer);

    if (pointee.isVolatileQualified())
      buffer << ">";
    if (pointee.isConstQualified())
      buffer << ">";

    return buffer.str().str();
  }

  std::string VisitObjCObjectType(const clang::ObjCObjectType *type) {
    llvm::SmallString<128> storage;
    llvm::raw_svector_ostream buffer(storage);

    // Make sure Obj-C `NSView` is printed differently from `NSView*`.
    buffer << "__cxxObjCObject<";
    emitObjCObjectPointer(type, buffer);
    buffer << ">";

    return buffer.str().str();
  }

  std::string VisitVectorType(const clang::VectorType *type) {
    return (Twine("SIMD") + std::to_string(type->getNumElements()) + "<" +
            Visit(type->getElementType().getTypePtr()) + ">")
        .str();
  }

  std::string VisitArrayType(const clang::ArrayType *type) {
    llvm::SmallString<128> storage;
    llvm::raw_svector_ostream buffer(storage);
    buffer << "[";
    emitWithCVQualifiers(buffer, type->getElementType());
    buffer << "]";
    return buffer.str().str();
  }

  std::string VisitConstantArrayType(const clang::ConstantArrayType *type) {
    llvm::SmallString<128> storage;
    llvm::raw_svector_ostream buffer(storage);
    buffer << "Vector<";
    emitWithCVQualifiers(buffer, type->getElementType());
    buffer << ", ";
    buffer << type->getSExtSize();
    buffer << ">";
    return buffer.str().str();
  }
};

struct TemplateArgumentPrinter
    : clang::ConstTemplateArgumentVisitor<TemplateArgumentPrinter, void,
                                          llvm::raw_svector_ostream &> {
  TemplateInstantiationNamePrinter typePrinter;

  TemplateArgumentPrinter(NameImporter *nameImporter, ImportNameVersion version)
      : typePrinter(nameImporter, version) {}

  void VisitTemplateArgument(const clang::TemplateArgument &arg,
                             llvm::raw_svector_ostream &buffer) {
    // Print "_" as a fallback if we couldn't emit a more meaningful type name.
    buffer << "_";
  }

  void VisitTypeTemplateArgument(const clang::TemplateArgument &arg,
                                 llvm::raw_svector_ostream &buffer) {
    auto ty = arg.getAsType();

    typePrinter.emitWithCVQualifiers(buffer, ty);
  }

  void VisitIntegralTemplateArgument(const clang::TemplateArgument &arg,
                                     llvm::raw_svector_ostream &buffer) {
    buffer << "_";
    if (arg.getIntegralType()->isBuiltinType()) {
      buffer << typePrinter.Visit(arg.getIntegralType().getTypePtr()) << "_";
    }
    auto value = arg.getAsIntegral();
    if (value.isNegative()) {
      value.negate();
      buffer << "Neg_";
    }
    value.print(buffer, arg.getIntegralType()->isSignedIntegerType());
  }

  void VisitDeclarationTemplateArgument(const clang::TemplateArgument &arg,
                                        llvm::raw_svector_ostream &buffer) {
    buffer << "__cxxDecl<";
    typePrinter.emitQualifiedName(arg.getAsDecl(), buffer);
    buffer << ", ";
    typePrinter.emitWithCVQualifiers(buffer, arg.getParamTypeForDecl());
    buffer << ">";
  }

  void VisitNullPtrTemplateArgument(const clang::TemplateArgument &arg,
                                    llvm::raw_svector_ostream &buffer) {
    buffer << "nil as ";
    // The type is printed to distinguish e.g. `(int*)nullptr` from
    // `(float*)nullptr`.
    typePrinter.emitWithCVQualifiers(buffer, arg.getNullPtrType());
  }

  void VisitPackTemplateArgument(const clang::TemplateArgument &arg,
                                 llvm::raw_svector_ostream &buffer) {
    VisitTemplateArgumentArray(arg.getPackAsArray(), buffer);
  }

  void VisitTemplateArgumentArray(ArrayRef<clang::TemplateArgument> args,
                                  llvm::raw_svector_ostream &buffer) {
    bool needsComma = false;
    for (auto &arg : args) {
      // Do not try to print empty packs.
      if (arg.getKind() == clang::TemplateArgument::ArgKind::Pack &&
          arg.getPackAsArray().empty())
        continue;

      if (needsComma)
        buffer << ", ";
      Visit(arg, buffer);
      needsComma = true;
    }
  }

  void VisitTemplateTemplateArgument(const clang::TemplateArgument &arg,
                                     llvm::raw_svector_ostream &buffer) {
    auto templateName = arg.getAsTemplate();
    if (auto templateDecl = templateName.getAsTemplateDecl()) {
      typePrinter.emitQualifiedName(templateDecl, buffer);
    } else {
      buffer << "_";
    }
  }
};

} // end anonymous namespace

std::string swift::importer::printClassTemplateSpecializationName(
    const clang::ClassTemplateSpecializationDecl *decl,
    NameImporter *nameImporter, ImportNameVersion version) {
  TemplateArgumentPrinter templateArgPrinter(nameImporter, version);

  llvm::SmallString<128> storage;
  llvm::raw_svector_ostream buffer(storage);
  decl->printName(buffer);
  buffer << "<";
  templateArgPrinter.VisitTemplateArgumentArray(
      decl->getTemplateArgs().asArray(), buffer);
  buffer << ">";
  return buffer.str().str();
}
