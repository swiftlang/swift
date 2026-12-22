//===--- TypeCheckDistributed.cpp - Distributed ---------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2021 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// This file implements type checking support for Swift's concurrency model.
//
//===----------------------------------------------------------------------===//
#include "TypeCheckConcurrency.h"
#include "TypeCheckDistributed.h"
#include "TypeChecker.h"
#include "swift/AST/ASTWalker.h"
#include "swift/AST/ConformanceLookup.h"
#include "swift/AST/Initializer.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/ProtocolConformance.h"
#include "swift/AST/DistributedDecl.h"
#include "swift/AST/NameLookupRequests.h"
#include "swift/AST/TypeCheckRequests.h"
#include "swift/AST/ImportCache.h"
#include "swift/AST/ExistentialLayout.h"
#include "swift/AST/SourceFile.h"
#include "swift/AST/ASTPrinter.h"

using namespace swift;

// ==== ------------------------------------------------------------------------

bool swift::ensureDistributedModuleLoaded(const ValueDecl *decl) {
  auto &C = decl->getASTContext();
  auto moduleAvailable = evaluateOrDefault(
      C.evaluator, DistributedModuleIsAvailableRequest{decl}, false);
  return moduleAvailable;
}

bool
DistributedModuleIsAvailableRequest::evaluate(Evaluator &evaluator,
                                              const ValueDecl *decl) const {
  auto &C = decl->getASTContext();

  auto DistributedModule = C.getLoadedModule(C.Id_Distributed);
  if (!DistributedModule) {
    decl->diagnose(diag::distributed_decl_needs_explicit_distributed_import,
                   decl)
        .fixItAddImport("Distributed");
    return false;
  }

  auto &importCache = C.getImportCache();
  if (importCache.isImportedBy(DistributedModule, decl->getDeclContext())) {
    return true;
  }

  // seems we're missing the Distributed module, ask to import it explicitly
  decl->diagnose(diag::distributed_decl_needs_explicit_distributed_import,
                 decl);
  return false;
}

/******************************************************************************/
/************ LOCATING AD-HOC PROTOCOL REQUIREMENT IMPLS **********************/
/******************************************************************************/

static AbstractFunctionDecl *findDistributedAdHocRequirement(
    NominalTypeDecl *decl, Identifier identifier,
    std::function<bool(AbstractFunctionDecl *)> matchFn) {
  auto &C = decl->getASTContext();

  // It would be nice to check if this is a DistributedActorSystem
  // "conforming" type, but we can't do this as we invoke this function WHILE
  // deciding if the type conforms or not;

  // Not via `ensureDistributedModuleLoaded` to avoid generating a warning,
  // we won't be emitting the offending decl after all.
  if (!C.getLoadedModule(C.Id_Distributed)) {
    return nullptr;
  }

  llvm::SmallVector<ValueDecl *, 2> results;
  decl->lookupQualified(decl, DeclNameRef(identifier),
                        SourceLoc(), NLFlags::QualifiedDefault, results);
  for (auto value : results) {
    auto func = dyn_cast<AbstractFunctionDecl>(value);
    if (func && matchFn(func))
      return func;
  }

  return nullptr;
}

AbstractFunctionDecl *
GetDistributedActorSystemRemoteCallFunctionRequest::evaluate(
    Evaluator &evaluator, NominalTypeDecl *decl, bool isVoidReturn) const {
  auto &C = decl->getASTContext();
  auto callId = isVoidReturn ? C.Id_remoteCallVoid : C.Id_remoteCall;

  return findDistributedAdHocRequirement(
      decl, callId, [isVoidReturn](AbstractFunctionDecl *func) {
        return func->isDistributedActorSystemRemoteCall(isVoidReturn);
      });
}

AbstractFunctionDecl *
GetDistributedTargetInvocationEncoderRecordArgumentFunctionRequest::evaluate(
    Evaluator &evaluator, NominalTypeDecl *decl) const {
  auto &C = decl->getASTContext();

  return findDistributedAdHocRequirement(
      decl, C.Id_recordArgument, [](AbstractFunctionDecl *func) {
        return func->isDistributedTargetInvocationEncoderRecordArgument();
      });
}

AbstractFunctionDecl *
GetDistributedTargetInvocationEncoderRecordReturnTypeFunctionRequest::evaluate(
    Evaluator &evaluator, NominalTypeDecl *decl) const {
  auto &C = decl->getASTContext();

  return findDistributedAdHocRequirement(
      decl, C.Id_recordReturnType, [](AbstractFunctionDecl *func) {
        return func->isDistributedTargetInvocationEncoderRecordReturnType();
      });
}

AbstractFunctionDecl *
GetDistributedTargetInvocationEncoderRecordErrorTypeFunctionRequest::evaluate(
    Evaluator &evaluator, NominalTypeDecl *decl) const {
  auto &C = decl->getASTContext();
  return findDistributedAdHocRequirement(
      decl, C.Id_recordErrorType, [](AbstractFunctionDecl *func) {
        return func->isDistributedTargetInvocationEncoderRecordErrorType();
      });
}

AbstractFunctionDecl *
GetDistributedTargetInvocationDecoderDecodeNextArgumentFunctionRequest::evaluate(
    Evaluator &evaluator, NominalTypeDecl *decl) const {
  auto &C = decl->getASTContext();
  return findDistributedAdHocRequirement(
      decl, C.Id_decodeNextArgument, [](AbstractFunctionDecl *func) {
        return func->isDistributedTargetInvocationDecoderDecodeNextArgument();
      });
}

AbstractFunctionDecl *
GetDistributedTargetInvocationResultHandlerOnReturnFunctionRequest::evaluate(
    Evaluator &evaluator, NominalTypeDecl *decl) const {
  auto &C = decl->getASTContext();
  return findDistributedAdHocRequirement(
      decl, C.Id_onReturn, [](AbstractFunctionDecl *func) {
        return func->isDistributedTargetInvocationResultHandlerOnReturn();
      });
}

// ==== ------------------------------------------------------------------------

/// Add Fix-It text for the given protocol type to inherit DistributedActor.
void swift::diagnoseDistributedFunctionInNonDistributedActorProtocol(
    const ProtocolDecl *proto, InFlightDiagnostic &diag) {
  if (proto->getInherited().empty()) {
    SourceLoc fixItLoc = proto->getBraces().Start;
    diag.fixItInsert(fixItLoc, ": DistributedActor");
  } else {
    // Similar to how Sendable FitIts do this, we insert at the end of
    // the inherited types.
    SourceLoc fixItLoc = proto->getInherited().getEndLoc();
    diag.fixItInsertAfter(fixItLoc, ", DistributedActor");
  }
}


/// Add Fix-It text for the given nominal type to adopt Codable.
///
/// Useful when 'Codable' is the 'SerializationRequirement' and a non-Codable
/// function parameter or return value type is detected.
void swift::addCodableFixIt(
    const NominalTypeDecl *nominal, InFlightDiagnostic &diag) {
  if (nominal->getInherited().empty()) {
    SourceLoc fixItLoc = nominal->getBraces().Start;
    diag.fixItInsert(fixItLoc, ": Codable");
  } else {
    SourceLoc fixItLoc = nominal->getInherited().getEndLoc();
    diag.fixItInsertAfter(fixItLoc, ", Codable");
  }
}

// ==== ------------------------------------------------------------------------

bool IsDistributedActorRequest::evaluate(
    Evaluator &evaluator, NominalTypeDecl *nominal) const {
  // Protocols are actors if they inherit from `DistributedActor`.
  if (auto protocol = dyn_cast<ProtocolDecl>(nominal)) {
    auto &ctx = protocol->getASTContext();
    auto *distributedActorProtocol = ctx.getDistributedActorDecl();
    if (!distributedActorProtocol)
      return false;

    return (protocol == distributedActorProtocol ||
            protocol->inheritsFrom(distributedActorProtocol));
  }

  // Class declarations are 'distributed actors' if they are declared with
  // 'distributed actor'
  auto classDecl = dyn_cast<ClassDecl>(nominal);
  if(!classDecl)
    return false;

  return classDecl->isExplicitDistributedActor();
}

// ==== ------------------------------------------------------------------------

static bool checkAdHocRequirementAccessControl(
    NominalTypeDecl *decl,
    ProtocolDecl *proto,
    AbstractFunctionDecl *func) {
  if (!func)
    return true;

  // === check access control
  if (func->getEffectiveAccess() == decl->getEffectiveAccess()) {
    return false;
  }

  func->diagnose(diag::witness_not_accessible_type, diag::RequirementKind::Func,
                 func, /*isSetter=*/false,
                 /*requiredAccess=*/AccessLevel::Public, AccessLevel::Public,
                 proto);
      return true;
}

static bool diagnoseMissingAdHocProtocolRequirement(ASTContext &C, Identifier identifier, NominalTypeDecl *decl) {
  assert(decl);
  auto FixitLocation = decl->getBraces().Start;

  // Prepare the indent (same as `printRequirementStub`)
  StringRef ExtraIndent;
  StringRef CurrentIndent =
      Lexer::getIndentationForLine(C.SourceMgr, decl->getStartLoc(), &ExtraIndent);

  llvm::SmallString<128> Text;
  llvm::raw_svector_ostream OS(Text);
  ExtraIndentStreamPrinter Printer(OS, CurrentIndent);

  Printer.printNewline();
  Printer.printIndent();
  Printer << (decl->getFormalAccess() == AccessLevel::Public ? "public " : "");

  if (identifier == C.Id_remoteCall) {
    Printer << "nonisolated(nonsending) "
               "func remoteCall<Act, Err, Res>("
               "on actor: Act, "
               "target: RemoteCallTarget, "
               "invocation: inout InvocationEncoder, "
               "throwing: Err.Type, "
               "returning: Res.Type) "
               "async throws -> Res "
               "where Act: DistributedActor, "
               "Act.ID == ActorID, "
               "Err: Error, "
               "Res: SerializationRequirement";
  } else if (identifier == C.Id_remoteCallVoid) {
    Printer << "nonisolated(nonsending) "
               "func remoteCallVoid<Act, Err>("
               "on actor: Act, "
               "target: RemoteCallTarget, "
               "invocation: inout InvocationEncoder, "
               "throwing: Err.Type"
               ") async throws "
               "where Act: DistributedActor, "
               "Act.ID == ActorID, "
               "Err: Error";
  } else if (identifier == C.Id_recordArgument) {
    Printer << "mutating func recordArgument<Value: SerializationRequirement>(_ argument: RemoteCallArgument<Value>) throws";
  } else if (identifier == C.Id_recordReturnType) {
    Printer << "mutating func recordReturnType<Res: SerializationRequirement>(_ resultType: Res.Type) throws";
  } else if (identifier == C.Id_decodeNextArgument) {
    Printer << "mutating func decodeNextArgument<Argument: SerializationRequirement>() throws -> Argument";
  } else if (identifier == C.Id_onReturn) {
    Printer << "func onReturn<Success: SerializationRequirement>(value: Success) async throws";
  } else {
    llvm_unreachable("Unknown identifier for diagnosing ad-hoc missing requirement.");
  }

  /// Print the "{ <#code#> }" placeholder body
  Printer << " {\n";
  Printer << ExtraIndent << getCodePlaceholder();
  Printer.printNewline();
  Printer.printIndent();
  Printer << "}\n";

  decl->diagnose(
      diag::distributed_actor_system_conformance_missing_adhoc_requirement,
      decl, identifier);
  decl->diagnose(diag::missing_witnesses_general)
      .fixItInsertAfter(FixitLocation, Text.str());

  return true;
}

bool swift::checkDistributedActorSystemAdHocProtocolRequirements(
    ASTContext &C,
    ProtocolDecl *Proto,
    NormalProtocolConformance *Conformance,
    Type Adoptee,
    bool diagnose) {
  auto decl = Adoptee->getAnyNominal();
  auto anyMissingAdHocRequirements = false;

  // ==== ----------------------------------------------------------------------
  // Check the ad-hoc requirements of 'DistributedActorSystem":
  if (Proto->isSpecificProtocol(KnownProtocolKind::DistributedActorSystem)) {
    // - remoteCall
    auto remoteCallDecl =
        getRemoteCallOnDistributedActorSystem(decl, /*isVoidReturn=*/false);
    if (!remoteCallDecl && diagnose) {
      anyMissingAdHocRequirements = diagnoseMissingAdHocProtocolRequirement(C, C.Id_remoteCall, decl);
    }
    if (checkAdHocRequirementAccessControl(decl, Proto, remoteCallDecl)) {
      anyMissingAdHocRequirements = true;
    }

    // - remoteCallVoid
    auto remoteCallVoidDecl =
        getRemoteCallOnDistributedActorSystem(decl, /*isVoidReturn=*/true);
    if (!remoteCallVoidDecl && diagnose) {
      anyMissingAdHocRequirements = diagnoseMissingAdHocProtocolRequirement(C, C.Id_remoteCallVoid, decl);
    }
    if (checkAdHocRequirementAccessControl(decl, Proto, remoteCallVoidDecl)) {
      anyMissingAdHocRequirements = true;
    }

    return anyMissingAdHocRequirements;
  }

  // ==== ----------------------------------------------------------------------
  // Check the ad-hoc requirements of 'DistributedTargetInvocationEncoder'
  if (Proto->isSpecificProtocol(KnownProtocolKind::DistributedTargetInvocationEncoder)) {
    // - recordArgument
    auto recordArgumentDecl =
        getRecordArgumentOnDistributedInvocationEncoder(decl);
    if (!recordArgumentDecl) {
      anyMissingAdHocRequirements = diagnoseMissingAdHocProtocolRequirement(C, C.Id_recordArgument, decl);
    }
    if (checkAdHocRequirementAccessControl(decl, Proto, recordArgumentDecl)) {
      anyMissingAdHocRequirements = true;
    }

    // - recordReturnType
    auto recordReturnTypeDecl =
        getRecordReturnTypeOnDistributedInvocationEncoder(decl);
    if (!recordReturnTypeDecl) {
      anyMissingAdHocRequirements = diagnoseMissingAdHocProtocolRequirement(C, C.Id_recordReturnType, decl);
    }
    if (checkAdHocRequirementAccessControl(decl, Proto, recordReturnTypeDecl)) {
      anyMissingAdHocRequirements = true;
    }

    return anyMissingAdHocRequirements;
  }

  // ==== ----------------------------------------------------------------------
  // Check the ad-hoc requirements of 'DistributedTargetInvocationDecoder'
  if (Proto->isSpecificProtocol(KnownProtocolKind::DistributedTargetInvocationDecoder)) {
    // - decodeNextArgument
    auto decodeNextArgumentDecl =
        getDecodeNextArgumentOnDistributedInvocationDecoder(decl);
    if (!decodeNextArgumentDecl) {
      anyMissingAdHocRequirements = diagnoseMissingAdHocProtocolRequirement(C, C.Id_decodeNextArgument, decl);
    }
    if (checkAdHocRequirementAccessControl(decl, Proto, decodeNextArgumentDecl)) {
      anyMissingAdHocRequirements = true;
    }

    return anyMissingAdHocRequirements;
  }

  // === -----------------------------------------------------------------------
  // Check the ad-hoc requirements of 'DistributedTargetInvocationResultHandler'
  if (Proto->isSpecificProtocol(KnownProtocolKind::DistributedTargetInvocationResultHandler)) {
    // - onReturn
    auto onReturnDecl =
        getOnReturnOnDistributedTargetInvocationResultHandler(decl);
    if (!onReturnDecl) {
      anyMissingAdHocRequirements = diagnoseMissingAdHocProtocolRequirement(C, C.Id_onReturn, decl);
    }
    if (checkAdHocRequirementAccessControl(decl, Proto, onReturnDecl)) {
      anyMissingAdHocRequirements = true;
    }

    return anyMissingAdHocRequirements;
  }

  assert(!anyMissingAdHocRequirements &&
         "Should have returned in appropriate type checking block earlier!");
  return false;
}

/// Whether \p repr refers to \p decl, either because it has already been
/// resolved to it or because it is spelled with that name.
static bool declRefTypeReprRefersTo(TypeRepr *repr, const TypeDecl *decl) {
  auto *declRefRepr = dyn_cast_or_null<DeclRefTypeRepr>(repr);
  if (!declRefRepr || !decl)
    return false;

  if (declRefRepr->isBound())
    return declRefRepr->getBoundDecl() == decl;

  return declRefRepr->getNameRef().isSimpleName(decl->getName());
}

/// Find the location after which `<any Codable>` can be inserted in order to
/// parameterize a bare `DistributedActorSystem` constraint on \p paramDecl,
/// covering both spellings:
///
///     <ActorSystem: DistributedActorSystem>
///     <ActorSystem> where ActorSystem: DistributedActorSystem
///
/// Returns an invalid location when no such constraint is spelled out, e.g.
/// when it is already parameterized, in which case the requirement is abstract
/// for some other reason and inserting arguments would not be valid.
static SourceLoc
findBareDistributedActorSystemConstraintLoc(GenericTypeParamDecl *paramDecl,
                                           ProtocolDecl *systemProto) {
  // --- `<ActorSystem: DistributedActorSystem>`
  auto inherited = paramDecl->getInherited();
  for (auto i : inherited.getIndices()) {
    auto inheritedTy = inherited.getResolvedType(i);
    if (!inheritedTy)
      continue;

    if (auto *existential = inheritedTy->getAs<ExistentialType>())
      inheritedTy = existential->getConstraintType();

    auto *protoTy = inheritedTy->getAs<ProtocolType>();
    if (protoTy && protoTy->getDecl() == systemProto)
      return inherited.getEntry(i).getSourceRange().End;
  }

  // --- `<ActorSystem> where ActorSystem: DistributedActorSystem`
  auto *ownerDecl = paramDecl->getDeclContext()->getAsDecl();
  auto *genericCtx = ownerDecl ? ownerDecl->getAsGenericContext() : nullptr;
  auto *whereClause =
      genericCtx ? genericCtx->getTrailingWhereClause() : nullptr;
  if (!whereClause)
    return SourceLoc();

  for (const auto &req : whereClause->getRequirements()) {
    if (req.getKind() != RequirementReprKind::TypeConstraint || req.isInvalid())
      continue;

    if (!declRefTypeReprRefersTo(req.getSubjectRepr(), paramDecl))
      continue;

    auto *constraintRepr =
        dyn_cast_or_null<DeclRefTypeRepr>(req.getConstraintRepr());
    if (constraintRepr && !constraintRepr->hasGenericArgList() &&
        declRefTypeReprRefersTo(constraintRepr, systemProto))
      return constraintRepr->getEndLoc();
  }

  return SourceLoc();
}

/// Emit a note on \p ext suggesting a `where` clause that gives the actor's
/// `ActorSystem` a concrete `SerializationRequirement`.
static bool emitConstrainExtensionSerializationRequirementNote(
    ExtensionDecl *ext, GenericTypeParamDecl *paramDecl,
    ProtocolDecl *systemProto) {
  if (!systemProto)
    return false;

  // `AS: DistributedActorSystem<any Codable>`
  llvm::SmallString<64> constraint;
  constraint += paramDecl->getName().str();
  constraint += ": ";
  constraint += systemProto->getName().str();
  constraint += "<any Codable>";

  auto diagnoseWith = [&](SourceLoc loc, StringRef fixIt, bool insertAfter) {
    auto diag = ext->diagnose(
        diag::
            distributed_actor_target_serialization_req_not_concrete_extension_note);
    if (insertAfter)
      diag.fixItInsertAfter(loc, fixIt);
    else
      diag.fixItInsert(loc, fixIt);
  };

  // Append to an existing `where` clause, if there is one
  if (auto *whereClause = ext->getTrailingWhereClause()) {
    auto reqs = whereClause->getRequirements();
    if (reqs.empty())
      return false;

    auto lastReqLoc = reqs.back().getSourceRange().End;
    if (!lastReqLoc.isValid())
      return false;

    llvm::SmallString<72> fixIt;
    fixIt += ", ";
    fixIt += constraint;
    diagnoseWith(lastReqLoc, fixIt, /*insertAfter=*/true);
    return true;
  }

  // Otherwise introduce one just before the extension's braces
  auto braceLoc = ext->getBraces().Start;
  if (!braceLoc.isValid())
    return false;

  llvm::SmallString<72> fixIt;
  fixIt += " where ";
  fixIt += constraint;
  fixIt += " ";
  diagnoseWith(braceLoc, fixIt, /*insertAfter=*/false);
  return true;
}

/// Emit a note on the `ActorSystem` generic parameter of the enclosing actor,
/// suggesting to constrain it to a system with a concrete
/// `SerializationRequirement`.
static void emitAbstractSerializationRequirementNote(ASTContext &C,
                                                     ValueDecl *valueDecl,
                                                     Type actorSystemTy) {
  auto genericParamTy = actorSystemTy->getAs<GenericTypeParamType>();
  if (!genericParamTy)
    return;

  auto *paramDecl = genericParamTy->getDecl();
  if (!paramDecl)
    return;

  auto *systemProto = C.getDistributedActorSystemDecl();

  // When the target is declared in an extension, constrain the extension
  // rather than the actor: the actor declaration may live in another file or
  // module, and may legitimately want to stay generic over its actor system.
  if (auto *ext = dyn_cast<ExtensionDecl>(valueDecl->getDeclContext())) {
    if (emitConstrainExtensionSerializationRequirementNote(ext, paramDecl,
                                                           systemProto))
      return;
  }

  auto fixItLoc =
      findBareDistributedActorSystemConstraintLoc(paramDecl, systemProto);

  auto diag = paramDecl->diagnose(
      diag::distributed_actor_target_serialization_req_not_concrete_note,
      paramDecl->getDeclaredInterfaceType());
  if (fixItLoc.isValid())
    diag.fixItInsertAfter(fixItLoc, "<any Codable>");
}

static bool diagnoseAbstractDistributedSerializationRequirement(
    ValueDecl *valueDecl, Type serializationRequirement, bool diagnose) {
  if (serializationRequirement->isExistentialType())
    return false;

  if (!diagnose)
    return true;

  auto &C = valueDecl->getASTContext();

  // Name the 'ActorSystem' rather than the requirement itself in the
  // diagnostic; that is the type the user has to constrain
  auto *nominal = valueDecl->getDeclContext()->getSelfNominalTypeDecl();
  if (!nominal)
    return true;

  Type actorSystemTy;
  if (isa<ProtocolDecl>(nominal)) {
    actorSystemTy = getConcreteReplacementForProtocolActorSystemType(valueDecl);
  } else if (nominal->isDistributedActor()) {
    actorSystemTy = getDistributedActorSystemType(nominal);
  }

  if (!actorSystemTy || actorSystemTy->hasError())
    return true; // whatever went wrong there is diagnosed elsewhere

  valueDecl->diagnose(
      diag::distributed_actor_target_serialization_req_not_concrete, valueDecl,
      actorSystemTy);
  emitAbstractSerializationRequirementNote(C, valueDecl, actorSystemTy);
  return true;
}

static bool checkDistributedTargetResultType(
    ValueDecl *valueDecl,
    Type serializationRequirement,
    bool diagnose) {
  auto &C = valueDecl->getASTContext();

  if (serializationRequirement->hasError())
    return false; // error of the type would be diagnosed elsewhere

  Type resultType;
  if (auto func = dyn_cast<FuncDecl>(valueDecl)) {
    resultType = func->mapTypeIntoEnvironment(func->getResultInterfaceType());
  } else if (auto var = dyn_cast<VarDecl>(valueDecl)) {
    // Distributed computed properties are always getters,
    // so get the get accessor for mapping the type into context:
    auto getter = var->getAccessor(swift::AccessorKind::Get);
    resultType = getter->mapTypeIntoEnvironment(var->getInterfaceType());
  } else {
    llvm_unreachable("Unsupported distributed target");
  }

  if (resultType->isVoid())
    return false;

  // --- Special case: `-> some/any P` where P is a `@Resolvable protocol`
  // Wire format encodes the actor's `id` as a Codable ActorID,
  // so the existential/opaque does not need to conform to the serialization requirement.
  bool skipCodableCheck = false;
  auto resolvableMatch = findDistributedResolvableExistentialOrOpaqueProtocol(resultType);
  if (resolvableMatch.isAmbiguous) {
    if (diagnose) {
      valueDecl->diagnose(
          diag::distributed_actor_func_result_resolvable_protocol_composition_ambiguous,
          resultType, valueDecl);
      valueDecl->diagnose(
          diag::distributed_actor_func_resolvable_protocol_composition_ambiguous_note);
    }
    return true;
  }

  if (auto *resolvableProto = resolvableMatch.proto) {
    auto protocolSystemTy =
        getResolvableProtocolConcreteActorSystemType(resolvableProto);
    if (!protocolSystemTy) {
      if (diagnose) {
        valueDecl->diagnose(
            diag::distributed_actor_func_result_resolvable_protocol_no_concrete_actor_system,
            resultType, valueDecl, resolvableProto->getName());
      }
      return true;
    }

    auto enclosingSystemTy =
        getConcreteReplacementForProtocolActorSystemType(valueDecl);

    if (enclosingSystemTy && !enclosingSystemTy->isEqual(protocolSystemTy)) {
      if (diagnose) {
        valueDecl->diagnose(
            diag::distributed_actor_func_result_resolvable_actor_system_mismatch,
            resultType, valueDecl,
            resolvableProto->getName(), protocolSystemTy);
        resolvableProto->diagnose(
            diag::distributed_actor_func_result_resolvable_actor_system_mismatch_note,
            resolvableProto->getName(), protocolSystemTy);
      }
      return true;
    }

    // `@Resolvable protocol` result — skip Codable check, wire uses actor ID
    skipCodableCheck = true;
  }

  if (!skipCodableCheck) {
    // We can only check the result type if we actually know what the
    // serialization requirement is
    if (diagnoseAbstractDistributedSerializationRequirement(
            valueDecl, serializationRequirement, diagnose))
      return true;

    auto isCodableRequirement =
        checkDistributedSerializationRequirementIsExactlyCodable(
            C, serializationRequirement);

    // Collect extra "SerializationRequirement: SomeProtocol" requirements
    auto srl = serializationRequirement->getExistentialLayout();
    for (auto serializationReq: srl.getProtocols()) {
      auto conformance = checkConformance(resultType, serializationReq);
      if (conformance.isInvalid()) {
        if (diagnose) {
          llvm::StringRef conformanceToSuggest = isCodableRequirement ?
                                                 "Codable" : // Codable is a typealias, easier to diagnose like that
                                                 serializationReq->getNameStr();

          auto diag = valueDecl->diagnose(
              diag::distributed_actor_target_result_not_codable,
              resultType,
              valueDecl,
              conformanceToSuggest
          );

          if (isCodableRequirement) {
            if (auto resultNominalType = resultType->getAnyNominal()) {
              addCodableFixIt(resultNominalType, diag);
            }
          }
        }

        return true;
      }
    }
  }

  return false;
}

bool swift::checkDistributedActorSystem(const NominalTypeDecl *system) {
  auto nominal = const_cast<NominalTypeDecl *>(system);

  // ==== Ensure the Distributed module is available,
  // without it there's no reason to check the decl in more detail anyway.
  if (!swift::ensureDistributedModuleLoaded(nominal))
    return true;

  // A 'distributed actor' cannot double as an actor system.
  if (nominal->isDistributedActor()) {
    nominal->diagnose(diag::distributed_actor_cannot_be_actor_system);
    return true;
  }

  // === AssociatedTypes
  // --- SerializationRequirement MUST be a protocol TODO(distributed): rdar://91663941
  // we may lift this in the future and allow classes but this requires more
  // work to enable associatedtypes to be constrained to class or protocol,
  // which then will unlock using them as generic constraints in protocols.
  Type requirementTy = getDistributedActorSystemSerializationType(nominal);

  if (auto existentialTy = requirementTy->getAs<ExistentialType>()) {
    requirementTy = existentialTy->getConstraintType();
  }

  if (auto alias = dyn_cast<TypeAliasType>(requirementTy.getPointer())) {
    auto concreteReqTy = alias->getDesugaredType();
    if (isa<ProtocolCompositionType>(concreteReqTy)) {
      // ok, protocol composition is fine as requirement,
      // since special case of just a single protocol
    } else if (isa<ProtocolType>(concreteReqTy)) {
      // ok, protocols is exactly what we want to be used as constraints here
    } else {
      nominal->diagnose(diag::distributed_actor_system_serialization_req_must_be_protocol,
                        requirementTy);
      return true;
    }
  }

  // all good, didn't find any errors
  return false;
}

/// Check whether the function is a proper distributed function
///
/// \returns \c true if there was a problem with adding the attribute, \c false
/// otherwise.
bool swift::checkDistributedFunction(AbstractFunctionDecl *func) {
  if (!func->isDistributed())
    return false;

  // ==== Ensure the Distributed module is available,
  if (!swift::ensureDistributedModuleLoaded(func))
    return true;

  auto &C = func->getASTContext();
  return evaluateOrDefault(C.evaluator,
                           CheckDistributedFunctionRequest{func},
                           false); // no error if cycle
}

/// Emit a fix-it suggesting to constrain the `@Resolvable` \p resolvableProto's
/// `Self.ActorSystem` to the enclosing actor's system type (or a placeholder
/// when no concrete enclosing system is known).
static void emitResolvableProtocolMissingActorSystemFixit(
    ProtocolDecl *resolvableProto, Type enclosingSystemTy) {
  auto fixItLoc = resolvableProto->getBraces().Start;
  if (!fixItLoc.isValid())
    return;

  llvm::SmallString<64> fixIt;
  fixIt += " where Self.ActorSystem == ";
  if (enclosingSystemTy && !enclosingSystemTy->hasError() &&
      !enclosingSystemTy->is<GenericTypeParamType>() &&
      !enclosingSystemTy->is<ArchetypeType>()) {
    fixIt += enclosingSystemTy->getString();
  } else {
    fixIt += "<#ActorSystem#>";
  }
  fixIt += " ";
  resolvableProto
      ->diagnose(
          diag::distributed_actor_func_param_resolvable_protocol_no_concrete_actor_system_fixit,
          resolvableProto->getName())
      .fixItInsert(fixItLoc, fixIt);
}

/// Classify `T` as `any P` / `some P` for the purpose of the embedded
/// Phase 2 diagnostic. Returns "'any'"/"'some'" when the type is an
/// existential or opaque/generic type whose conformances include
/// non-marker protocols - i.e. when proxying would require the
/// `@Resolvable` `$P` stub machinery, which Embedded doesn't support yet.
/// Returns empty when the type is concrete, or only refers to marker
/// protocols (like `any AnyObject`).
///
/// Pass both the interface type (may be a `GenericTypeParamType` for
/// `some P` params) and the contextual type (mapped into the function's
/// generic environment) to catch both forms.
///
/// Distributed `self` and concrete distributed-actor types are excluded:
/// the synthesized thunk handles them via `is-remote` dispatch, not the
/// `$P` proxy machinery.
static StringRef classifyAnySomeForEmbedded(Type interfaceTy,
                                            Type contextualTy) {
  if ((!interfaceTy || interfaceTy->hasError()) &&
      (!contextualTy || contextualTy->hasError()))
    return {};

  auto hasNonMarkerProtocol =
      [](llvm::ArrayRef<ProtocolDecl *> protos) -> bool {
        for (auto *p : protos) {
          if (!p->isMarkerProtocol())
            return true;
        }
        return false;
      };

  // `any P` / protocol composition like `any P & Q`.
  if (interfaceTy && (interfaceTy->isAnyExistentialType() ||
                      interfaceTy->isConstraintType())) {
    auto layout = interfaceTy->getExistentialLayout();
    llvm::SmallVector<ProtocolDecl *, 2> protos(layout.getProtocols().begin(),
                                                layout.getProtocols().end());
    if (hasNonMarkerProtocol(protos))
      return "'any'";
  }

  // `some P` / generic parameter constrained to P. Use the contextual
  // type (after `mapTypeIntoEnvironment`) to get the archetype's
  // `getConformsTo()` list.
  if (contextualTy) {
    if (auto archetype = contextualTy->getAs<ArchetypeType>()) {
      if (hasNonMarkerProtocol(archetype->getConformsTo()))
        return "'some'";
    }
  }

  return {};
}

/// Additional checks to distributed functions when in Embedded Swift.
static bool checkEmbeddedDistributedFunction(AbstractFunctionDecl *func) {
  auto &C = func->getASTContext();
  if (!C.LangOpts.hasFeature(Feature::Embedded))
    return false; // nothing to check

  // Implicit generic params introduced by `some P` parameters are handled
  // per-parameter below so the diagnostic points at the offending `some P`
  // rather than the function as a whole. A user-written generic param is
  // permitted only when it is equivalent to `some P` for an `@Resolvable`
  // `P` - i.e. its only non-marker requirement is a single conformance with
  // a `$P` wire stub - since that is exactly the shape the per-parameter
  // check below already knows how to lower. Anything else (a bare `<T>`, a
  // non-Resolvable protocol bound, an ambiguous multi-protocol bound, etc.)
  // has no wire representation Embedded can lower to.
  if (auto *genericParams = func->getGenericParams()) {
    for (auto *param : genericParams->getParams()) {
      if (param->isOpaqueType())
        continue;

      Type contextualTy =
          func->mapTypeIntoEnvironment(param->getDeclaredInterfaceType());
      auto resolvable =
          findDistributedResolvableExistentialOrOpaqueProtocol(contextualTy);
      if (!resolvable.proto ||
          !getDistributedResolvableProtocolStubDecl(resolvable.proto)) {
        func->diagnose(diag::distributed_embedded_generic_func_not_supported, func);
        return true;
      }
    }
  }

  bool anyMissing = false;

  // Reject parameter shapes embedded can't lower. Embedded accepts exactly the
  // shapes non-embedded accepts:
  //   - `any P` / `some P` where P is `@Resolvable`: accepted; the thunk
  //     substitutes the wire-level `$P` stub. `some P` needs no generic
  //     substitution because it is always monomorphized to `$P` (the embedded
  //     encoder has no `recordGenericSubstitution`, which is fine).
  //   - `any P` / `some P` where P is not `@Resolvable`: rejected; there is no
  //     `$P` wire stub, so the existential/opaque type has no wire shape.
  for (auto *param : *func->getParameters()) {
    Type paramTy = func->mapTypeIntoEnvironment(param->getInterfaceType());
    Type printableParamTy = param->getInterfaceType();

    if (auto kind = classifyAnySomeForEmbedded(printableParamTy, paramTy);
        !kind.empty()) {
      auto resolvable =
          findDistributedResolvableExistentialOrOpaqueProtocol(paramTy);
      auto *stub = resolvable.proto
                       ? getDistributedResolvableProtocolStubDecl(resolvable.proto)
                       : nullptr;

      if (!stub) {
        // `any P` / `some P` where P is not `@Resolvable`: no `$P` wire stub
        // exists for the parameter to travel as.
        func->diagnose(
            diag::distributed_embedded_any_some_param_not_supported,
            param->getArgumentName(), printableParamTy, func);
        anyMissing = true;
        continue;
      }
      // `any P` / `some P` with `@Resolvable`: accepted; the thunk substitutes `$P`.
    }
  }

  // Reject return shapes embedded can't lower, mirroring the parameter loop.
  // The one asymmetry vs. parameters: a `some P` *return* is never supported
  // (even for `@Resolvable` P), because the synthesized thunk's local branch
  // returns the real underlying type while the remote branch returns `$P`,
  // which the opaque return type's single-underlying-type rule cannot unify.
  // This matches non-embedded, where the same shape fails to compile. `any P`
  // returns (for `@Resolvable` P) are supported, so steer users there.
  if (auto *funcDecl = dyn_cast<FuncDecl>(func)) {
    Type returnInterfaceTy = funcDecl->getResultInterfaceType();
    if (!returnInterfaceTy->isVoid()) {
      Type returnTy = funcDecl->mapTypeIntoEnvironment(returnInterfaceTy);

      if (auto kind = classifyAnySomeForEmbedded(returnInterfaceTy, returnTy);
          !kind.empty()) {
        auto resolvable =
            findDistributedResolvableExistentialOrOpaqueProtocol(returnTy);
        auto *stub = resolvable.proto
                         ? getDistributedResolvableProtocolStubDecl(resolvable.proto)
                         : nullptr;

        if (kind == "'some'") {
          // `some P` returns are unsupported. For `@Resolvable` P, `any P`
          // returns work, so suggest that; otherwise fall to the unified
          // not-supported message.
          if (auto *proto = resolvable.proto) {
            func->diagnose(
                diag::distributed_embedded_some_result_not_supported,
                returnInterfaceTy, func, proto->getName().str());
          } else {
            func->diagnose(
                diag::distributed_embedded_any_some_result_not_supported,
                returnInterfaceTy, func);
          }
          return true;
        }

        if (!stub) {
          // `any P` where P is not `@Resolvable`.
          func->diagnose(
              diag::distributed_embedded_any_some_result_not_supported,
              returnInterfaceTy, func);
          return true;
        }
        // `any P` with `@Resolvable`: accepted; the thunk substitutes `$P`.
      }
    }
  }

  return anyMissing;
}

static bool isResolvableMacroStub(FuncDecl *func);

/// The actor system of the distributed actor (or 'DistributedActor'
/// constrained protocol) which \p func is a member of, in the generic
/// environment of \p func: a concrete actor system, or an archetype which is
/// constrained by the generic signature.
Type swift::getDistributedActorSystemTypeOfMember(AbstractFunctionDecl *func) {
  auto &C = func->getASTContext();
  auto *DC = func->getDeclContext();
  auto *nominal = DC->getSelfNominalTypeDecl();
  if (!nominal)
    return Type();

  Type systemTy;
  if (isa<ProtocolDecl>(nominal)) {
    auto *actorProto = C.getDistributedActorDecl();
    auto *systemAssocType =
        actorProto ? actorProto->getAssociatedType(C.Id_ActorSystem) : nullptr;
    if (!systemAssocType)
      return Type();
    systemTy =
        DependentMemberType::get(DC->getSelfInterfaceType(), systemAssocType);
  } else if (nominal->isDistributedActor()) {
    systemTy = getDistributedActorSystemType(nominal);
  }
  if (!systemTy || systemTy->hasError())
    return Type();
  return func->mapTypeIntoEnvironment(systemTy);
}

/// The synchronous oneway thunk of a '@oneway' distributed function hands a
/// remote call to 'remoteCallOneway' on 'DistributedOnewayActorSystem'.
/// Require the actor system to be known to conform to it: either a concrete
/// conforming type or a generic parameter / associated type constrained to it.
///
/// \returns true if the actor system is not known to conform, which was
/// diagnosed.
static bool checkDistributedOnewayActorSystem(AbstractFunctionDecl *func) {
  auto *funcDecl = dyn_cast<FuncDecl>(func);
  if (!funcDecl || !funcDecl->hasDistributedOnewayThunk())
    return false;

  // The '@Resolvable' macro copies the requirement, which is diagnosed.
  if (isResolvableMacroStub(funcDecl))
    return false;

  // Without an actor system other diagnostics apply.
  Type systemTy = getDistributedActorSystemTypeOfMember(func);
  if (!systemTy)
    return false;

  auto &C = func->getASTContext();
  auto *onewayProto =
      C.getProtocol(KnownProtocolKind::DistributedOnewayActorSystem);
  if (onewayProto && !lookupConformance(systemTy, onewayProto).isInvalid())
    return false;

  bool isConcrete = !systemTy->is<ArchetypeType>() &&
                    !systemTy->isTypeParameter();
  func->diagnose(diag::oneway_distributed_requires_oneway_actor_system,
                 func, isConcrete,
                 isConcrete ? systemTy->mapTypeOutOfEnvironment() : Type());
  return true;
}

bool CheckDistributedFunctionRequest::evaluate(
    Evaluator &evaluator, AbstractFunctionDecl *func) const {
  if (auto *accessor = dyn_cast<AccessorDecl>(func)) {
    auto *var = cast<VarDecl>(accessor->getStorage());
    assert(var->isDistributed() && accessor->isDistributedGetter());
  } else {
    assert(func->isDistributed());
  }

  auto &C = func->getASTContext();

  /// If no distributed module is available, then no reason to even try checks.
  if (!C.getLoadedModule(C.Id_Distributed)) {
    func->diagnose(diag::distributed_decl_needs_explicit_distributed_import,
                   func);
    return true;
  }

  // Embedded Swift: reject parameter/return language shapes embedded cannot
  // lower (user-written generics, `some P`, non-`@Resolvable` `any P`) before
  // the standard per-parameter conformance check below, so those shapes get a
  // single targeted diagnostic rather than also tripping the generic
  // "does not conform to serialization requirement" diagnostic.
  if (checkEmbeddedDistributedFunction(func))
    return true;

  // A '@oneway' distributed function requires a 'DistributedOnewayActorSystem'.
  if (checkDistributedOnewayActorSystem(func))
    return true;

  Type serializationReqType =
      getDistributedActorSerializationType(func->getDeclContext());

  for (auto param: *func->getParameters()) {
    // --- Check the parameter conforming to serialization requirements
    if (!serializationReqType->hasError()) {
      // --- Check parameters for 'SerializationRequirement' conformance
      auto paramTy = func->mapTypeIntoEnvironment(param->getInterfaceType());

      // --- Special case: `param: some/any P` where P is a `@Resolvable protocol`.
      bool skipSerializationRequirementCheck = false;
      auto resolvableMatch = findDistributedResolvableExistentialOrOpaqueProtocol(paramTy);
      if (resolvableMatch.isAmbiguous) {
        func->diagnose(
            diag::distributed_actor_func_param_resolvable_protocol_composition_ambiguous,
            param->getArgumentName(), param->getInterfaceType(), func);
        func->diagnose(
            diag::distributed_actor_func_resolvable_protocol_composition_ambiguous_note);
        return true;
      }

      if (auto *resolvableProto = resolvableMatch.proto) {
        auto enclosingSystemTy =
            getConcreteReplacementForProtocolActorSystemType(func);
        auto protocolSystemTy =
            getResolvableProtocolConcreteActorSystemType(resolvableProto);
        if (!protocolSystemTy) {
          func->diagnose(
              diag::distributed_actor_func_param_resolvable_protocol_no_concrete_actor_system,
              param->getArgumentName(), param->getInterfaceType(), func,
              resolvableProto->getName());
          emitResolvableProtocolMissingActorSystemFixit(resolvableProto,
                                                       enclosingSystemTy);
          return true;
        }

        if (enclosingSystemTy && !enclosingSystemTy->isEqual(protocolSystemTy)) {
          // The actor system of the `any P` and actor we're making the call on
          // must match, because we need to form a `$P.resolve(param.id, using: self.system)`
          // call.
          func->diagnose(
              diag::distributed_actor_func_param_resolvable_actor_system_mismatch,
              param->getArgumentName(), param->getInterfaceType(), func,
              resolvableProto->getName(), protocolSystemTy,
              enclosingSystemTy);
          resolvableProto->diagnose(
              diag::distributed_actor_func_param_resolvable_actor_system_mismatch_note,
              resolvableProto->getName(), protocolSystemTy);
          return true;
        }

        // Skip the serialization-requirement check for this parameter;
        // We know it is a distributed actor protocol on the same actor system.
        // We also know that it is a `@Resolvable protocol` and `any/some P`,
        // which does itself not conform to e.g. `Codable`
        skipSerializationRequirementCheck = true;
      }

      if (!skipSerializationRequirementCheck) {
        // We can only check the parameter type if we actually know what the
        // serialization requirement is
        if (diagnoseAbstractDistributedSerializationRequirement(
                func, serializationReqType, /*diagnose=*/true))
          return true;

        // If the requirement is exactly `Codable` we diagnose it a bit nicer
        auto serializationRequirementIsCodable =
            checkDistributedSerializationRequirementIsExactlyCodable(
                C, serializationReqType);

        auto srl = serializationReqType->getExistentialLayout();
        for (auto req: srl.getProtocols()) {
          if (!checkConformance(paramTy, req)) {
            auto diag = func->diagnose(
                diag::distributed_actor_func_param_not_codable,
                param->getArgumentName(), param->getInterfaceType(), func,
                serializationRequirementIsCodable ? "Codable"
                                                  : req->getNameStr());

            if (auto paramNominalTy = paramTy->getAnyNominal()) {
              addCodableFixIt(paramNominalTy, diag);
            } // else, no nominal type to suggest the fixit for, e.g. a closure

            return true;
          }
        }
      }
    }

    // --- Check parameters for various illegal modifiers
    if (param->isInOut()) {
      param->diagnose(
          diag::distributed_actor_func_inout,
          param->getName(),
          func
      ).fixItRemove(SourceRange(param->getTypeSourceRangeForDiagnostics().Start,
                                param->getTypeSourceRangeForDiagnostics().Start.getAdvancedLoc(1)));
      // FIXME(distributed): the fixIt should be on param->getSpecifierLoc(), but that Loc is invalid for some reason?
      return true;
    }

    if (param->getSpecifier() == ParamSpecifier::LegacyShared ||
        param->getSpecifier() == ParamSpecifier::LegacyOwned ||
        param->getSpecifier() == ParamSpecifier::Consuming ||
        param->getSpecifier() == ParamSpecifier::Borrowing) {
      param->diagnose(
          diag::distributed_actor_func_unsupported_specifier,
          ParamDecl::getSpecifierSpelling(param->getSpecifier()),
          param->getName(),
          func);
      return true;
    }

    if (param->isVariadic()) {
      param->diagnose(
          diag::distributed_actor_func_variadic,
          param->getName(),
          func
      );
    }
  }

  // --- Result type must be either void or a serialization requirement conforming type
  if (checkDistributedTargetResultType(func, serializationReqType,
                                       /*diagnose=*/true)) {
    return true;
  }

  return false;
}

/// Check whether the function is a proper distributed computed property
///
/// \param diagnose Whether to emit a diagnostic when a problem is encountered.
///
/// \returns \c true if there was a problem with adding the attribute, \c false
/// otherwise.
bool swift::checkDistributedActorProperty(VarDecl *var, bool diagnose) {
  // without the distributed module, we can't check any of these.
  if (!ensureDistributedModuleLoaded(var))
    return true;

  /// === Check if the declaration is a valid combination of attributes
  if (var->isStatic()) {
    if (diagnose)
      var->diagnose(diag::distributed_property_cannot_be_static,
                    var->getName());
    // TODO(distributed): fixit, offer removing the static keyword
    return true;
  }

  // it is not a computed property
  if (var->isLet() || var->hasStorageOrWrapsStorage()) {
    if (diagnose)
      var->diagnose(diag::distributed_property_can_only_be_computed, var);
    return true;
  }

  // distributed properties cannot have setters
  if (var->getWriteImpl() != swift::WriteImplKind::Immutable) {
    if (diagnose)
      var->diagnose(diag::distributed_property_can_only_be_computed_get_only,
                    var->getName());
    return true;
  }

  auto serializationRequirement =
      getDistributedActorSerializationType(var->getDeclContext());

  if (checkDistributedTargetResultType(var, serializationRequirement, diagnose)) {
    return true;
  }

  return false;
}

// ==== ------------------------------------------------------------------------

void TypeChecker::checkDistributedActor(SourceFile *SF, NominalTypeDecl *nominal) {
  if (!nominal || !nominal->isDistributedActor())
    return;

  // ==== Ensure the Distributed module is available,
  // without it there's no reason to check the decl in more detail anyway.
  if (!swift::ensureDistributedModuleLoaded(nominal))
    return;

  if (nominal->getFormalAccess() == AccessLevel::Open) {
    // we should have outright banned 'open' for all actors, but seems we didn't.
    // distributed actor synthesis always previously crashed if someone were to
    // declare one as open, so we're banning it now, rather than leave it crashing.
    (void) nominal->diagnose(diag::access_control_open_bad_decl);
  }

  auto &C = nominal->getASTContext();
  auto loc = nominal->getLoc();

  // Fail gracefully if theDistributed module is imported, but 'DistributedActor'
  // protocol fails to resolve for some reason.
  auto *distributedActorProto = C.getDistributedActorDecl();
  if (!distributedActorProto) {
    C.Diags.diagnose(loc, diag::broken_stdlib_type, "DistributedActor");
    return;
  }

  recordRequiredImportAccessLevelForDecl(distributedActorProto, nominal,
                                         nominal->getEffectiveAccess(), loc);

  // In Embedded Swift the serialization surface is monomorphized: every
  // recordArgument / decodeNextArgument / onReturn call, and the synthesized
  // receiver-side dispatch, resolves to a concrete per-type overload on the
  // actor system's encoder/decoder/handler. That requires a concrete
  // `ActorSystem`. An actor generic over its actor system has an archetype
  // system with no such overloads, so reject it up front with a clear error
  // instead of failing confusingly later during synthesis.
  //
  // Only concrete distributed actors carry a bound `ActorSystem`; the
  // `DistributedActor` protocol (and its extensions) reach this check too, but
  // `getDistributedActorSystemType` asserts on a `ProtocolDecl`
  if (C.LangOpts.hasFeature(Feature::Embedded) && !isa<ProtocolDecl>(nominal)) {
    Type systemTy = getDistributedActorSystemType(nominal);
    if (systemTy && !systemTy->hasError() && !systemTy->getAnyNominal()) {
      nominal->diagnose(
          diag::distributed_embedded_generic_actor_system_not_supported);
      return;
    }
  }

  // ==== Constructors
  // --- Get the default initializer
  // If applicable, this will create the default 'init(transport:)' initializer
  (void)nominal->getDefaultInitializer();

  for (auto member : nominal->getMembers()) {
    // --- Ensure 'distributed func' all thunks
    if (auto *var = dyn_cast<VarDecl>(member)) {
      if (!var->isDistributed())
        continue;

      // Embedded Swift does not support 'distributed var' (computed distributed
      // properties): the synthesized receive-side dispatch table only walks
      // 'distributed func' members, so a remote property read would have no
      // matching dispatch branch and would fail at runtime. Diagnose the
      // declaration rather than allowing that silent runtime failure, and skip
      // synthesizing a thunk for it.
      if (C.LangOpts.hasFeature(Feature::Embedded)) {
        var->diagnose(diag::distributed_embedded_distributed_var_not_supported,
                      var->getName());
        continue;
      }

      if (auto thunk = var->getDistributedThunk())
        SF->addDelayedFunction(thunk);

      continue;
    }

    // --- Ensure 'distributed func' all thunks
    if (auto func = dyn_cast<AbstractFunctionDecl>(member)) {
      if (auto dtor = dyn_cast<DestructorDecl>(func)) {
        ASTContext &C = dtor->getASTContext();
        auto selfDecl = dtor->getImplicitSelfDecl();
        selfDecl->addAttribute(new (C) KnownToBeLocalAttr(true));
      }
      if (!func->isDistributed())
        continue;

      if (!isa<ProtocolDecl>(nominal)) {
        auto systemTy = getConcreteReplacementForProtocolActorSystemType(func);
        if (!systemTy || systemTy->hasError()) {
          nominal->diagnose(
              diag::distributed_actor_conformance_missing_system_type,
              nominal->getName());
          return;
        }
      }

      if (auto thunk = func->getDistributedThunk()) {
        SF->addDelayedFunction(thunk);
      }
      if (auto onewayThunk = func->getDistributedOnewayThunk()) {
        SF->addDelayedFunction(onewayThunk);
      }
    }
  }
}

bool TypeChecker::checkDistributedFunc(FuncDecl *func) {
  return swift::checkDistributedFunction(func);
}

/// Whether 'func' is a stub the '@Resolvable' macro synthesized for a protocol
/// requirement, in 'extension P where Self: _DistributedActorStub'. The stub
/// copies the requirement's attributes, and the requirement itself is
/// diagnosed, so diagnosing the stub again would only duplicate the error.
static bool isResolvableMacroStub(FuncDecl *func) {
  auto *ext = dyn_cast<ExtensionDecl>(func->getDeclContext());
  if (!ext || !isa_and_nonnull<ProtocolDecl>(ext->getExtendedNominal()))
    return false;

  auto *SF = ext->getParentSourceFile();
  if (!SF || SF->getFulfilledMacroRole() != MacroRole::Extension)
    return false;

  auto *stubProto = func->getASTContext().get_DistributedActorStubDecl();
  if (!stubProto)
    return false;

  for (auto req : ext->getGenericSignature().getRequirements()) {
    if (req.getKind() == RequirementKind::Conformance &&
        req.getProtocolDecl() == stubProto)
      return true;
  }
  return false;
}

void TypeChecker::checkDistributedOnewayAvailability(FuncDecl *func) {
  if (!func->isDistributed() || !func->isOneway() || func->isImplicit())
    return;

  // Embedded Swift has no OS availability; the runtime ships with the binary.
  auto &C = func->getASTContext();
  if (C.LangOpts.hasFeature(Feature::Embedded))
    return;

  if (isResolvableMacroStub(func))
    return;

  // Both thunks of a '@oneway' distributed function use SwiftStdlib 6.6 API
  // ('remoteCallOneway' and 'RemoteCallTarget.isOnewayTarget').
  TypeChecker::checkAvailability(
      func->getLoc(), C.getDistributedOnewayFunctionAvailability(), func,
      [&](AvailabilityDomain domain, AvailabilityRange range) {
        return C.Diags.diagnose(func->getLoc(),
                                diag::oneway_distributed_only_version_newer,
                                func, domain, range);
      });
}

bool TypeChecker::checkDistributedMemberIsolation(ValueDecl *decl) {
  bool isDistributed = decl->getAttrs().hasAttribute<DistributedActorAttr>();
  bool isDistributedActorStoredProperty = false;
  if (!isDistributed) {
    if (auto *var = dyn_cast<VarDecl>(decl)) {
      auto *nominal = var->getDeclContext()->getSelfNominalTypeDecl();
      isDistributedActorStoredProperty =
          nominal && nominal->isDistributedActor() &&
          !var->isStatic() && !var->isSpecialDistributedActorProperty() &&
          (var->hasStorage() || var->hasAttachedPropertyWrapper() ||
           var->getAttrs().hasAttribute<LazyAttr>());
    }
  }
  if (!isDistributed && !isDistributedActorStoredProperty)
    return false;

  // Isolation inference attaches implicit isolation attributes to the
  // declaration, so only consider the ones written in source.
  auto hasExplicitNonisolated = [](const Decl *d) {
    auto *attr =
        d->getAttrs().getAttribute<NonisolatedAttr>(/*AllowInvalid=*/true);
    return attr && !attr->isImplicit();
  };

  // An explicit 'nonisolated' on a 'distributed func' is diagnosed when
  // checking the attribute.
  if (isa<AbstractFunctionDecl>(decl) && hasExplicitNonisolated(decl))
    return false;

  // A '@concurrent distributed func' is not isolated to the actor, but calls
  // to it on a potentially remote actor still go through its distributed
  // thunk.
  if (decl->getAttrs().hasAttribute<ConcurrentAttr>())
    return false;

  auto inferred = getInferredActorIsolation(decl);
  auto isolation = inferred.isolation;
  switch (isolation) {
  case ActorIsolation::ActorInstance:
  case ActorIsolation::Unspecified:
  case ActorIsolation::Erased:
    return false;

  case ActorIsolation::GlobalActor: {
    auto diagID = isDistributedActorStoredProperty
                      ? diag::distributed_isolated_member_global_actor_isolated
                      : diag::distributed_member_global_actor_isolated;
    auto diag = decl->diagnose(diagID, decl, isolation.getGlobalActor());
    if (auto globalActorAttr = decl->getGlobalActorAttr()) {
      if (!globalActorAttr->first->isImplicit())
        diag.fixItRemove(globalActorAttr->first->getRangeWithAt());
    }
    break;
  }

  case ActorIsolation::Nonisolated:
  case ActorIsolation::NonisolatedUnsafe:
  case ActorIsolation::NonisolatedConcurrent:
  case ActorIsolation::NonisolatedNonsending:
    if (!isDistributed)
      return false;
    decl->diagnose(diag::distributed_member_nonisolated, decl);
    break;
  }

  // Isolation inherited from an attribute on the enclosing extension is not
  // recorded as inferred, so point at the extension's attribute instead.
  if (inferred.source.isInferred()) {
    decl->diagnose(diag::actor_isolation_source, isolation, inferred.source);
  } else if (auto *ext = dyn_cast<ExtensionDecl>(decl->getDeclContext())) {
    SourceLoc extAttrLoc;
    if (isolation.isGlobalActor()) {
      auto ownAttr = decl->getGlobalActorAttr();
      if (!ownAttr || ownAttr->first->isImplicit())
        if (auto extAttr = ext->getGlobalActorAttr())
          extAttrLoc = extAttr->first->getLocation();
    }
    if (extAttrLoc.isValid())
      decl->getASTContext().Diags.diagnose(
          extAttrLoc, diag::distributed_member_isolation_from_extension);
  }

  return true;
}

ConstructorDecl*
GetDistributedRemoteCallTargetInitFunctionRequest::evaluate(
    Evaluator &evaluator,
    NominalTypeDecl *nominal) const {
  auto &C = nominal->getASTContext();

  // not via `ensureDistributedModuleLoaded` to avoid generating a warning,
  // we won't be emitting the offending decl after all.
  if (!C.getLoadedModule(C.Id_Distributed))
    return nullptr;

  if (!nominal->getDeclaredInterfaceType()->isEqual(
          C.getRemoteCallTargetType()))
    return nullptr;

  // The identifier is a `StaticString` in Embedded Swift.
  NominalTypeDecl *expectedParamDecl =
      C.LangOpts.hasFeature(Feature::Embedded) ? C.getStaticStringDecl()
                                               : C.getStringDecl();
  if (!expectedParamDecl)
    return nullptr;

  for (auto value : nominal->getMembers()) {
    auto ctor = dyn_cast<ConstructorDecl>(value);
    if (!ctor)
      continue;

    auto params = ctor->getParameters();
    if (params->size() != 1)
      continue;

    // _ identifier
    auto *param = params->get(0);
    if (!param->getArgumentName().empty())
      continue;

    if (param->getInterfaceType()->getAnyNominal() != expectedParamDecl)
      continue;

    return ctor;
  }

  return nullptr;
}

ConstructorDecl*
GetDistributedRemoteCallArgumentInitFunctionRequest::evaluate(
    Evaluator &evaluator,
    NominalTypeDecl *nominal) const {
  auto &C = nominal->getASTContext();

  // not via `ensureDistributedModuleLoaded` to avoid generating a warning,
  // we won't be emitting the offending decl after all.
  if (!C.getLoadedModule(C.Id_Distributed))
    return nullptr;

  if (!nominal->getDeclaredInterfaceType()->isEqual(
          C.getRemoteCallArgumentType()))
    return nullptr;

  for (auto value : nominal->getMembers()) {
    auto ctor = dyn_cast<ConstructorDecl>(value);
    if (!ctor)
      continue;

    auto params = ctor->getParameters();
    if (params->size() != 3)
      return nullptr;

    // --- param: label
    if (!params->get(0)->getArgumentName().is("label"))
      return nullptr;

    // --- param: name
    if (!params->get(1)->getArgumentName().is("name"))
      return nullptr;

    // --- param: value
    if (params->get(2)->getArgumentName() != C.Id_value)
      return nullptr;

    return ctor;
  }

  return nullptr;
}

NominalTypeDecl *
GetDistributedActorInvocationDecoderRequest::evaluate(Evaluator &evaluator,
                                                      NominalTypeDecl *actor) const {
  auto &ctx = actor->getASTContext();
  auto decoderTy = getAssociatedTypeOfDistributedSystemOfActor(
      actor, ctx.Id_InvocationDecoder);
  return decoderTy->getAnyNominal();
}

FuncDecl *
GetDistributedActorConcreteArgumentDecodingMethodRequest::evaluate(
    Evaluator &evaluator, NominalTypeDecl *decl) const {
  auto &ctx = decl->getASTContext();

  // In Embedded Swift, the `DistributedActorSystem` protocol has no
  // `SerializationRequirement` associated type. The user provides
  // per-type non-generic `decodeNextArgument(_: T.Type) -> T` overloads
  // on their concrete decoder; there is no single
  // `decodeNextArgument<Arg: ...>()` method to identify, and IRGen never
  // takes its address. Return null to short-circuit the search.
  if (ctx.LangOpts.hasFeature(Feature::Embedded))
    return nullptr;

  if (auto actor = dyn_cast<ClassDecl>(decl)) {
    auto *decoder = getDistributedActorInvocationDecoder(actor);
    // If distributed actor is generic over actor system, there is not
    // going to be a concrete decoder.
    if (!decoder)
      return nullptr;

    auto decoderTy = decoder->getDeclaredInterfaceType();

    auto members =
        TypeChecker::lookupMember(actor->getDeclContext(), decoderTy,
                                  DeclNameRef(ctx.Id_decodeNextArgument));

    // typealias SerializationRequirement = any ...
    auto serializationTy = getAssociatedTypeOfDistributedSystemOfActor(
        actor, ctx.Id_SerializationRequirement);

    if (!serializationTy->is<ExistentialType>())
      return nullptr;

    SmallVector<ProtocolDecl *, 4> serializationRequirements;
    {
      auto layout = serializationTy->getExistentialLayout();
      llvm::copy(layout.getProtocols(),
                 std::back_inserter(serializationRequirements));
    }

    SmallVector<FuncDecl *, 2> candidates;
    // Looking for `decodeNextArgument<Arg: <SerializationReq>>() throws -> Arg`
    for (auto &member : members) {
      auto *FD = dyn_cast<FuncDecl>(member.getValueDecl());
      if (!FD || FD->hasAsync() || !FD->hasThrows())
        continue;

      auto *params = FD->getParameters();
      // No arguments.
      if (params->size() != 0)
        continue;

      auto genericParamList = FD->getGenericParams();
      // A single generic parameter.
      if (genericParamList->size() != 1)
        continue;

      auto paramTy =
          genericParamList->getParams()[0]->getDeclaredInterfaceType();

      // `decodeNextArgument` should return its generic parameter value
      if (!FD->getResultInterfaceType()->isEqual(paramTy))
        continue;

      // Let's find out how many serialization requirements does this method cover e.g. `Codable` is two requirements - `Encodable` and `Decodable`.
      auto nextArgumentSig = FD->getGenericSignature();
      bool okay =
          llvm::all_of(serializationRequirements, [&](ProtocolDecl *p) -> bool {
            return nextArgumentSig->requiresProtocol(paramTy, p);
          });

      // If the current method covers all of the serialization requirements,
      // it's a match. Note that it might also have other requirements, but
      // we let that go as long as there are no two candidates that differ
      // only in generic requirements.
      if (okay)
        candidates.push_back(FD);
    }

    // Type-checker should reject any definition of invocation decoder
    // that doesn't have a correct version of `decodeNextArgument` declared.
    assert(candidates.size() == 1);
    return candidates.front();
  }

  /// No concrete candidate found, return null and perform the call via a
  /// witness
  return nullptr;
}
