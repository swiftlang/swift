//===--- CodeSynthesisDistributedActor.cpp --------------------------------===//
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

#include "TypeCheckDistributed.h"

#include "CodeSynthesis.h"
#include "DerivedConformance/DerivedConformance.h"
#include "TypeChecker.h"
#include "swift/AST/ASTMangler.h"
#include "swift/AST/AvailabilityDomain.h"
#include "swift/AST/AvailabilityQuery.h"
#include "swift/AST/AvailabilityRange.h"
#include "swift/AST/AvailabilitySpec.h"
#include "swift/AST/ASTPrinter.h"
#include "swift/AST/ConformanceLookup.h"
#include "swift/AST/DistributedDecl.h"
#include "swift/AST/ExistentialLayout.h"
#include "swift/AST/Expr.h"
#include "swift/AST/GenericEnvironment.h"
#include "swift/AST/Initializer.h"
#include "swift/AST/NameLookupRequests.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/SynthesizedDeclBuilder.h"
#include "swift/AST/TypeCheckRequests.h"
#include "swift/ClangImporter/ClangModule.h"
#include "swift/Sema/ConstraintSystem.h"
#include "llvm/ADT/MapVector.h"
#include "llvm/ADT/SmallString.h"
#include "llvm/ADT/StringExtras.h"

using namespace swift;

/******************************************************************************/
/*********************** DISTRIBUTED THUNK SYNTHESIS **************************/
/******************************************************************************/

static Expr *createDistributedTargetRef(ASTContext &C, Expr *base,
                                        FuncDecl *func) {
  // A distributed static func is incorrect, but we diagnose this elsewhere;
  // just don't form an incorrect member ref here
  if (!func->isInstanceMember())
    return UnresolvedDotExpr::createImplicit(C, base, func->getBaseName());

  return new (C) MemberRefExpr(base, SourceLoc(), ConcreteDeclRef(func),
                               DeclNameLoc(), /*Implicit=*/true);
}

static void forwardParameters(AbstractFunctionDecl *afd,
                              SmallVectorImpl<Expr*> &forwardingParams) {
  auto &C = afd->getASTContext();
  for (auto param : *afd->getParameters()) {
    forwardingParams.push_back(new (C) DeclRefExpr(
        ConcreteDeclRef(param), DeclNameLoc(), /*implicit=*/true,
        swift::AccessSemantics::Ordinary,
        afd->mapTypeIntoEnvironment(param->getInterfaceType())));
  }
}

static Type getDistributedResolvableProtocolStubType(Type ty) {
  if (!ty)
    return Type();
  auto match = findDistributedResolvableExistentialOrOpaqueProtocol(ty);
  if (!match)
    return Type();
  auto *stub = getDistributedResolvableProtocolStubDecl(match.proto);
  if (!stub)
    return Type();
  auto stubTy = stub->getDeclaredInterfaceType();
  if (!stubTy || stubTy->hasError())
    return Type();
  return stubTy;
}

/// Build `try $P.resolve(id: <idExpr>, using: <systemExpr>)`.
static Expr *createDistributedResolveCall(ASTContext &C,
                                          Type actorTy,
                                          Expr *idExpr,
                                          Expr *systemExpr) {
  auto *stubTypeExpr = TypeExpr::createImplicit(actorTy, C);
  DeclName resolveName(C, C.getIdentifier("resolve"),
                       {C.Id_id, C.getIdentifier("using")});
  auto *resolveExpr =
      UnresolvedDotExpr::createImplicit(C, stubTypeExpr, resolveName);
  auto *resolveArgList = ArgumentList::forImplicitCallTo(
      DeclNameRef(resolveName), {idExpr, systemExpr}, C);
  auto *resolveCall =
      CallExpr::createImplicit(C, resolveExpr, resolveArgList);
  return TryExpr::createImplicit(C, SourceLoc(), resolveCall);
}


/// Build the implicit member reference `<base>.<func>` to exactly \p func.
///
/// Synthesized code must not look the function up by name: the function may
/// have overloads, so a lookup by name could be ambiguous.
static Expr *createExactMemberRef(ASTContext &C, Expr *base,
                                  AbstractFunctionDecl *func) {
  // An invalid 'distributed static func' was already diagnosed; keep the
  // lookup by name so that its thunk fails to type-check gracefully.
  if (func->isStatic())
    return UnresolvedDotExpr::createImplicit(C, base, func->getBaseName());

  return new (C) MemberRefExpr(base, /*dotLoc=*/SourceLoc(),
                               ConcreteDeclRef(func), DeclNameLoc(),
                               /*implicit=*/true);
}

/// Mangle the target thunk in a way that we can look up the appropriate record.
static llvm::StringRef
mangleDistributedThunkForAccessorRecordName(
    ASTContext &C, AbstractFunctionDecl *thunk) {
  Mangle::ASTMangler mangler(C);

  // default mangling
  auto mangled =
      C.AllocateCopy(mangler.mangleDistributedThunkRef(cast<FuncDecl>(thunk)));
  return mangled;
}

/// Build the trap for code of a '@Resolvable' stub '$P' that only runs if the
/// stub is local, which it never is
static Expr *createDistributedStubLocalTrapCall(ASTContext &C,
                                                ValueDecl *member) {
  const auto implicit = true;
  const SourceLoc sloc = SourceLoc();
  if (auto *trapFn = C.getDistributedStubFatalError()) {
    auto *accessor = dyn_cast<AccessorDecl>(member);
    DeclName functionName =
        accessor ? accessor->getStorage()->getName() : member->getName();
    SmallString<32> functionNameBuf;
    StringRef functionNameStr =
        C.AllocateCopy(functionName.getString(functionNameBuf));
    Expr *function =
        new (C) StringLiteralExpr(functionNameStr, SourceRange(), implicit);
    return CallExpr::createImplicit(
        C,
        UnresolvedDeclRefExpr::createImplicit(C, trapFn->getBaseIdentifier()),
        ArgumentList::createImplicit(
            C, { Argument(sloc, C.getIdentifier("function"), function) }));
  }

  Expr *message = new (C) StringLiteralExpr(
      "Cannot execute local branch of distributed actor stub type",
      SourceRange(), implicit);
  return CallExpr::createImplicit(
      C,
      UnresolvedDeclRefExpr::createImplicit(C, C.getIdentifier("fatalError")),
      ArgumentList::forImplicitUnlabeled(C, {message}));
}

/// Synthesize, appending to \p stmts:
///
///   var $remoteCallIntervalID = _traceDistributedRemoteCall(
///     targetActor: self, targetIdentifier: "<mangledName>")
///
/// Returns the '$remoteCallIntervalID' variable, which 'synthesizeTraceRemoteCallEnd'
/// then closes. Split from the end so the begin can sit before the 'do' while
/// the end sits on both the success and the 'catch' paths inside it.
static VarDecl *
synthesizeTraceRemoteCallBegin(ASTContext &C, SourceLoc sloc, DeclNameLoc dloc,
                               AbstractFunctionDecl *thunk, VarDecl *selfDecl,
                               StringRef mangledName,
                               SmallVectorImpl<ASTNode> &stmts) {
  VarDecl *intervalIDVar =
      VarDeclBuilder(thunk, C.getIdentifier("$remoteCallIntervalID"))
          .introducer(VarDecl::Introducer::Var);

  Expr *args[] = {
      // targetActor: some DistributedActor
      new (C) DeclRefExpr(selfDecl, dloc, /*implicit=*/true,
                          AccessSemantics::Ordinary,
                          selfDecl->getInterfaceType()),
      // targetIdentifier: String
      new (C) StringLiteralExpr(mangledName, SourceRange(), /*implicit=*/true),
  };
  DeclName name(C, C.Id_traceDistributedRemoteCall,
                {C.Id_targetActor, C.Id_targetIdentifier});
  auto *beginCall = CallExpr::createImplicit(
      C, UnresolvedDeclRefExpr::createImplicit(C, name),
      ArgumentList::forImplicitCallTo(DeclNameRef(name), args, C));

  stmts.push_back(PatternBindingDecl::createImplicit(
      C, StaticSpellingKind::None, NamedPattern::createImplicit(C, intervalIDVar),
      beginCall, thunk));
  stmts.push_back(intervalIDVar);

  return intervalIDVar;
}

/// Synthesize the call that closes the interval opened by
/// 'synthesizeTraceRemoteCallBegin':
///
///   _traceDistributedRemoteCallEnd($remoteCallIntervalID)              // success
///   // or, if errorVar is not null:
///   _traceDistributedRemoteCallEnd($remoteCallIntervalID, error: $err) // failure
///
/// The callee is referenced by base name with labelled arguments, so a later
/// defaulted parameter does not break name resolution (mirrors the
/// encode-arguments wrapper). A null \p errorVar closes it as a success.
static Expr *
synthesizeTraceRemoteCallEnd(ASTContext &C, SourceLoc sloc, DeclNameLoc dloc,
                             VarDecl *intervalIDVar, VarDecl *errorVar) {
  auto implicit = true;
  SmallVector<Argument, 2> args;
  args.push_back(Argument(sloc, Identifier(),
                          new (C) DeclRefExpr(ConcreteDeclRef(intervalIDVar), dloc,
                                              implicit)));
  if (errorVar) {
    args.push_back(Argument(sloc, C.Id_error,
                            new (C) DeclRefExpr(ConcreteDeclRef(errorVar), dloc,
                                                implicit)));
  }
  DeclNameRef name(C.Id_traceDistributedRemoteCallEnd);
  return CallExpr::createImplicit(
      C, new (C) UnresolvedDeclRefExpr(name, DeclRefKind::Ordinary, dloc),
      ArgumentList::createImplicit(C, args));
}

/// Wrap \p remoteCallExpr so the outbound remote-call interval is measured
/// around exactly it: begins the interval (appended to \p stmts), then returns
/// the 'do'/'catch' that runs the call, closes the interval on both paths and
/// produces the call's result:
///
///   do {
///     let $result = try await system.remoteCall(...)
///     _traceDistributedRemoteCallEnd($remoteCallIntervalID)
///     return $result
///   } catch let $remoteCallError {
///     _traceDistributedRemoteCallEnd($remoteCallIntervalID, error: $remoteCallError)
///     throw $remoteCallError
///   }
///
/// For a 'Void' returning call there is no '$result'; the call runs, the
/// interval is closed, then the thunk returns.
static DoCatchStmt *
wrapTraceRemoteCall(ASTContext &C, SourceLoc sloc, DeclNameLoc dloc,
                    AbstractFunctionDecl *thunk, VarDecl *selfDecl,
                    StringRef mangledName, Expr *remoteCallExpr,
                    bool isVoidReturn, SmallVectorImpl<ASTNode> &stmts) {
  auto implicit = true;

  VarDecl *intervalIDVar = synthesizeTraceRemoteCallBegin(
      C, sloc, dloc, thunk, selfDecl, mangledName, stmts);

  VarDecl *errorVar =
      VarDeclBuilder(thunk, C.getIdentifier("$remoteCallError"))
          .introducer(VarDecl::Introducer::Let);

  // --- The 'do' body: run the call, close the interval, return the result
  SmallVector<ASTNode, 3> doBodyStmts;
  if (isVoidReturn) {
    doBodyStmts.push_back(remoteCallExpr);
    doBodyStmts.push_back(
        synthesizeTraceRemoteCallEnd(C, sloc, dloc, intervalIDVar, /*errorVar=*/nullptr));
    doBodyStmts.push_back(ReturnStmt::createImplicit(C, sloc, /*result=*/nullptr));
  } else {
    VarDecl *resultVar =
        VarDeclBuilder(thunk, C.getIdentifier("$remoteCallResult"))
            .introducer(VarDecl::Introducer::Let);
    doBodyStmts.push_back(PatternBindingDecl::createImplicit(
        C, StaticSpellingKind::None, NamedPattern::createImplicit(C, resultVar),
        remoteCallExpr, thunk));
    doBodyStmts.push_back(resultVar);
    doBodyStmts.push_back(
        synthesizeTraceRemoteCallEnd(C, sloc, dloc, intervalIDVar, /*errorVar=*/nullptr));
    doBodyStmts.push_back(ReturnStmt::createImplicit(
        C, sloc,
        new (C) DeclRefExpr(ConcreteDeclRef(resultVar), dloc, implicit)));
  }
  auto *doBody = BraceStmt::create(C, sloc, doBodyStmts, sloc, implicit);

  // --- 'catch let $remoteCallError': close the interval reporting the error
  // type, then rethrow
  auto *errorPattern = NamedPattern::createImplicit(C, errorVar);

  SmallVector<ASTNode, 2> catchBodyStmts;
  catchBodyStmts.push_back(
      synthesizeTraceRemoteCallEnd(C, sloc, dloc, intervalIDVar, errorVar));
  catchBodyStmts.push_back(new (C) ThrowStmt(
      sloc, new (C) DeclRefExpr(ConcreteDeclRef(errorVar), dloc, implicit)));
  auto *catchBody = BraceStmt::create(C, sloc, catchBodyStmts, sloc, implicit);

  auto *caseStmt = CaseStmt::createImplicit(C, CaseParentKind::DoCatch,
                                            {CaseLabelItem(errorPattern)},
                                            catchBody);

  return DoCatchStmt::create(thunk, LabeledStmtInfo(), sloc, sloc, TypeLoc(),
                             doBody, {caseStmt}, implicit);
}

/// Synthesize, appending to \p stmts:
///
///   var $encodeIntervalID = _traceDistributedEncodeArgumentsBegin(
///     targetActor: self, targetIdentifier: "<mangledName>",
///     argumentCount: <argumentCount>)
///
/// Returns the '$encodeIntervalID' variable. The encoding statements must then be
/// handed to 'synthesizeTraceEncodeArguments', which wraps them so the interval
/// is closed on every path.
static VarDecl *
synthesizeTraceEncodeArgumentsBegin(ASTContext &C, SourceLoc sloc,
                                    DeclNameLoc dloc,
                                    AbstractFunctionDecl *thunk,
                                    VarDecl *selfDecl, StringRef mangledName,
                                    unsigned argumentCount,
                                    SmallVectorImpl<ASTNode> &stmts) {
  VarDecl *intervalIDVar = VarDeclBuilder(thunk, C.getIdentifier("$encodeIntervalID"))
                            .introducer(VarDecl::Introducer::Var);

  Expr *beginArgs[] = {
      new (C) DeclRefExpr(selfDecl, dloc, /*implicit=*/true,
                          AccessSemantics::Ordinary,
                          selfDecl->getInterfaceType()),
      new (C) StringLiteralExpr(mangledName, SourceRange(), /*implicit=*/true),
      IntegerLiteralExpr::createFromUnsigned(C, argumentCount, sloc),
  };
  DeclName beginName(C, C.Id_traceDistributedEncodeArgumentsBegin,
                     {C.Id_targetActor, C.Id_targetIdentifier,
                      C.Id_argumentCount});
  auto *beginCall = CallExpr::createImplicit(
      C, UnresolvedDeclRefExpr::createImplicit(C, beginName),
      ArgumentList::forImplicitCallTo(DeclNameRef(beginName), beginArgs, C));

  stmts.push_back(PatternBindingDecl::createImplicit(
      C, StaticSpellingKind::None, NamedPattern::createImplicit(C, intervalIDVar),
      beginCall, thunk));
  stmts.push_back(intervalIDVar);

  return intervalIDVar;
}

/// Wrap the invocation encoding statements so the encoding interval is closed
/// on every path out of them:
///
///   do {
///     <encodingStmts>
///     _traceDistributedEncodeArgumentsEnd($encodeIntervalID)
///   } catch let $encodeError {
///     _traceDistributedEncodeArgumentsEnd($encodeIntervalID, error: $encodeError)
///     throw $encodeError
///   }
static DoCatchStmt *
synthesizeTraceEncodeArguments(ASTContext &C, SourceLoc sloc, DeclNameLoc dloc,
                               AbstractFunctionDecl *thunk,
                               VarDecl *intervalIDVar,
                               ArrayRef<ASTNode> encodingStmts) {
  auto implicit = true;

  VarDecl *errorVar = VarDeclBuilder(thunk, C.getIdentifier("$encodeError"))
                          .introducer(VarDecl::Introducer::Let);

  // Closes the encoding interval. Passing no error means the encoding
  // succeeded; passing one reports the error's type into the trace.
  //
  // The callee is referenced by its base name and the labels are attached to
  // the arguments, rather than forming a compound 'DeclName'. A compound name
  // has to spell the callee's *entire* parameter list, so it would stop
  // resolving the moment another defaulted parameter is added.
  auto endEncodingCall = [&](bool failed) -> Expr * {
    SmallVector<Argument, 2> args;

    args.push_back(Argument(sloc, Identifier(),
                            new (C) DeclRefExpr(ConcreteDeclRef(intervalIDVar),
                                                dloc, implicit)));
    if (failed) {
      args.push_back(Argument(sloc, C.Id_error,
                              new (C) DeclRefExpr(ConcreteDeclRef(errorVar),
                                                  dloc, implicit)));
    }

    DeclNameRef name(C.Id_traceDistributedEncodeArgumentsEnd);
    return CallExpr::createImplicit(
        C, new (C) UnresolvedDeclRefExpr(name, DeclRefKind::Ordinary, dloc),
        ArgumentList::createImplicit(C, args));
  };

  // --- The 'do' body: the encoding itself, then close the interval
  SmallVector<ASTNode, 8> doBodyStmts(encodingStmts.begin(),
                                      encodingStmts.end());
  doBodyStmts.push_back(endEncodingCall(/*failed=*/false));
  auto *doBody = BraceStmt::create(C, sloc, doBodyStmts, sloc, implicit);

  // --- 'catch let $encodeError': close the interval reporting the error type,
  // then rethrow
  auto *errorPattern = NamedPattern::createImplicit(C, errorVar);

  SmallVector<ASTNode, 2> catchBodyStmts;
  catchBodyStmts.push_back(endEncodingCall(/*failed=*/true));
  catchBodyStmts.push_back(new (C) ThrowStmt(
      sloc, new (C) DeclRefExpr(ConcreteDeclRef(errorVar), dloc, implicit)));
  auto *catchBody = BraceStmt::create(C, sloc, catchBodyStmts, sloc, implicit);

  auto *caseStmt = CaseStmt::createImplicit(
      C, CaseParentKind::DoCatch,
      {CaseLabelItem(errorPattern)}, catchBody);

  return DoCatchStmt::create(thunk, LabeledStmtInfo(), sloc, sloc, TypeLoc(),
                             doBody, {caseStmt}, implicit);
}

static std::pair<BraceStmt *, bool>
deriveBodyDistributed_thunk(AbstractFunctionDecl *thunk, void *context) {
  auto implicit = true;
  ASTContext &C = thunk->getASTContext();

  // mock locations, we're a thunk and don't really need detailed locations
  const SourceLoc sloc = SourceLoc();
  const DeclNameLoc dloc = DeclNameLoc();

  auto func = static_cast<FuncDecl *>(context);
  auto funcDC = func->getDeclContext();
  assert(funcDC->getSelfNominalTypeDecl() &&
         funcDC->getSelfNominalTypeDecl()->isDistributedActor() &&
         "Distributed function must be part of distributed actor");

  auto *selfNominal = funcDC->getSelfNominalTypeDecl();
  const bool isEmbeddedSystem =
      selfNominal && selfNominal->isDistributedActor() &&
      selfNominal->getASTContext().LangOpts.hasFeature(Feature::Embedded);

  auto selfDecl = thunk->getImplicitSelfDecl();
  selfDecl->addAttribute(new (C) KnownToBeLocalAttr(implicit));

  // === return type
  Type returnTy = func->getResultInterfaceType();
  auto isVoidReturn = returnTy->isVoid();

  // The synchronous oneway thunk of a '@oneway' distributed function runs
  // local calls on the actor via an implicit 'nowait' (enqueued without
  // awaiting) and hands remote calls to the synchronous 'remoteCallOneway'
  // on 'DistributedOnewayActorSystem'.
  const bool isSyncOneway = cast<FuncDecl>(thunk)->isDistributedOnewayThunk();

  // If the original function was marked invalid (e.g., invalid redeclaration)
  // or its '@oneway' attribute was invalidated after synthesis was requested,
  // leave the thunk body empty rather than failing to typecheck synthesized code.
  if (func->isInvalid() || (isSyncOneway && !func->hasDistributedOnewayThunk()))
    return {BraceStmt::createImplicit(C, {}), /*isTypeChecked=*/true};

  // === Type:
  StructDecl *RCT = C.getRemoteCallTargetDecl();
  assert(RCT && "Missing RemoteCalLTarget declaration");
  Type remoteCallTargetTy = RCT->getDeclaredInterfaceType();

  // === __isRemoteActor(self)
  ArgumentList *isRemoteArgs = ArgumentList::forImplicitSingle(
      C, /*label=*/Identifier(), new (C) DeclRefExpr(selfDecl, dloc, implicit));

  FuncDecl *isRemoteFn = C.getIsRemoteDistributedActor();
  assert(isRemoteFn && "Could not find 'is remote' function, is the "
                       "'_Distributed' module available?");
  auto isRemoteDeclRef =
      UnresolvedDeclRefExpr::createImplicit(C, isRemoteFn->getName());
  auto isRemote =
      CallExpr::createImplicit(C, isRemoteDeclRef, isRemoteArgs);

  // === local branch ----------------------------------------------------------
  BraceStmt *localBranchStmt;
  if (isDistributedActorStubMember(func)) {
    // A distributed thunk in a "stub" type will never execute the 'local'
    // branch, so don't generate code for it, and just immediately fatal error
    auto *trapCall = createDistributedStubLocalTrapCall(C, func);
    localBranchStmt = BraceStmt::create(C, sloc, {trapCall}, sloc, implicit);
  } else if (auto accessor = dyn_cast<AccessorDecl>(func)) {
    auto selfRefExpr = new (C) DeclRefExpr(selfDecl, dloc, implicit);

    auto var = accessor->getStorage();

    Expr *localPropertyAccess = new (C) MemberRefExpr(
        selfRefExpr, sloc, ConcreteDeclRef(var), dloc, implicit);
    localPropertyAccess =
        AwaitExpr::createImplicit(C, sloc, localPropertyAccess);
    if (accessor->hasThrows()) {
      localPropertyAccess =
          TryExpr::createImplicit(C, sloc, localPropertyAccess);
    }

    auto returnLocalPropertyAccess =
        ReturnStmt::createImplicit(C, sloc, localPropertyAccess);
    localBranchStmt =
        BraceStmt::create(C, sloc, {returnLocalPropertyAccess}, sloc, implicit);
  } else if (isSyncOneway) {
    // A '@oneway' distributed function's synchronous thunk enqueues the local
    // call without waiting for it. 'CSApply::lowerSynchronousNowait' lowers
    // this implicit 'NowaitExpr' to '_enqueueOnewayDistributed' for synchronous
    // functions (in all modes, including Embedded) or a task starting on
    // 'self' for 'async' functions.
    //
    //   nowait self.<func>(<params>)
    auto selfRefExpr = new (C) DeclRefExpr(selfDecl, dloc, implicit);

    SmallVector<Expr *, 4> forwardingParams;
    forwardParameters(thunk, forwardingParams);
    SmallVector<Argument, 4> forwardingArgs;
    auto *thunkParams = thunk->getParameters();
    for (unsigned i : indices(forwardingParams)) {
      forwardingArgs.push_back(
          Argument(sloc, thunkParams->get(i)->getArgumentName(),
                   forwardingParams[i]));
    }

    auto *call = CallExpr::createImplicit(
        C, createExactMemberRef(C, selfRefExpr, func),
        ArgumentList::createImplicit(C, forwardingArgs));
    Expr *localCall = NowaitExpr::createImplicit(C, sloc, call);
    localBranchStmt =
        BraceStmt::create(C, sloc, {localCall}, sloc, implicit);
  } else {
    // normal function
    auto selfRefExpr = new (C) DeclRefExpr(selfDecl, dloc, implicit);

    // -- forward arguments
    SmallVector<Expr*, 4> forwardingParams;
    forwardParameters(thunk, forwardingParams);
    auto forwardingArgList = ArgumentList::forImplicitCallTo(
        DeclNameRef(func->getName()), forwardingParams, C);
    auto funcDeclRef = createDistributedTargetRef(C, selfRefExpr, func);

    Expr *localFuncCall = CallExpr::createImplicit(C, funcDeclRef, forwardingArgList);
    localFuncCall = AwaitExpr::createImplicit(C, sloc, localFuncCall);
    if (func->hasThrows()) {
      localFuncCall = TryExpr::createImplicit(C, sloc, localFuncCall);
    }
    auto returnLocalFuncCall =
        ReturnStmt::createImplicit(C, sloc, localFuncCall);

    localBranchStmt =
        BraceStmt::create(C, sloc, {returnLocalFuncCall}, sloc, implicit);
  }
  // === remote branch  --------------------------------------------------------
  SmallVector<ASTNode, 8> remoteBranchStmts;
  // --- self.actorSystem
  auto systemRefExpr =
      UnresolvedDotExpr::createImplicit(
          C, new (C) DeclRefExpr(selfDecl, dloc, implicit),
          C.Id_actorSystem);

  VarDecl *systemVar =
      VarDeclBuilder(thunk, C.Id_system).introducer(VarDecl::Introducer::Let);

  Pattern *systemPattern = NamedPattern::createImplicit(C, systemVar);

  auto systemPB = PatternBindingDecl::createImplicit(
      C, StaticSpellingKind::None, systemPattern, systemRefExpr,
      thunk);

  remoteBranchStmts.push_back(systemPB);
  remoteBranchStmts.push_back(systemVar);

  // --- invocationEncoder = system.makeInvocationEncoder()
  VarDecl *invocationVar = VarDeclBuilder(thunk, C.Id_invocation)
                               .introducer(VarDecl::Introducer::Var);

  {
    Pattern *invocationPattern = NamedPattern::createImplicit(C, invocationVar);

    auto makeInvocationExpr = UnresolvedDotExpr::createImplicit(
        C, new (C) DeclRefExpr(ConcreteDeclRef(systemVar), dloc, implicit),
        DeclName(C.Id_makeInvocationEncoder));
    auto *makeInvocationArgs = ArgumentList::createImplicit(C, {});
    auto makeInvocationCallExpr =
        CallExpr::createImplicit(C, makeInvocationExpr, makeInvocationArgs);
    makeInvocationCallExpr->setThrows(nullptr);

    auto invocationEncoderPB = PatternBindingDecl::createImplicit(
        C, StaticSpellingKind::None, invocationPattern, makeInvocationCallExpr,
        thunk);
    remoteBranchStmts.push_back(invocationEncoderPB);
    remoteBranchStmts.push_back(invocationVar);
  }

  // --- Mangle the thunk name
  // Every remote call ('try nowait' or 'try await') uses the identifier of the
  // regular 'async' thunk, which has the accessor and accessible-function record.
  AbstractFunctionDecl *identifierThunk =
      isSyncOneway ? func->getDistributedThunk() : thunk;
  auto mangledAccessorRecordName =
      mangleDistributedThunkForAccessorRecordName(C, identifierThunk);

  // === Begin measuring how long encoding the invocation takes. The interval is
  // closed right after 'doneRecording' below, and also on the throwing path out
  // of any of the encoding calls, so it is never left open
  // Signpost tracing is not available in Embedded Swift.
  VarDecl *encodeIntervalIDVar = nullptr;
  if (!isEmbeddedSystem)
    encodeIntervalIDVar = synthesizeTraceEncodeArgumentsBegin(
        C, sloc, dloc, thunk, selfDecl, mangledAccessorRecordName,
        func->getParameters()->size(), remoteBranchStmts);

  // The encoding statements are collected separately so they can be wrapped in
  // a 'do'/'catch' that closes the encoding interval on every path
  SmallVector<ASTNode, 8> encodingStmts;

  // --- Recording invocation details
  // -- recordGenericSubstitution(s)
  // Skipped in Embedded Swift
  if (auto genEnv = thunk->getGenericEnvironment(); genEnv && !isEmbeddedSystem) {
    auto recordGenericSubstitutionName =
        DeclName(C, C.Id_recordGenericSubstitution,
                 /*labels=*/{Identifier()});
    auto recordGenericSubstitutionDeclRef =
        UnresolvedDeclRefExpr::createImplicit(C, recordGenericSubstitutionName);

    for (auto genParamType : genEnv->getGenericParams()) {
      auto tyExpr = TypeExpr::createImplicit(genEnv->mapTypeIntoEnvironment(genParamType), C);
      auto subTypeExpr = new (C) DotSelfExpr(
          tyExpr,
          sloc, sloc, tyExpr->getType());

      auto recordGenericSubArgsList =
          ArgumentList::forImplicitCallTo(
              recordGenericSubstitutionDeclRef->getName(),
              {subTypeExpr},
              C);

      Expr *recordGenericSub = CallExpr::createImplicit(
          C,
          UnresolvedDotExpr::createImplicit(
              C,
              new (C) DeclRefExpr(ConcreteDeclRef(invocationVar), dloc,
                                  implicit, AccessSemantics::Ordinary),
              recordGenericSubstitutionName),
          recordGenericSubArgsList);
      recordGenericSub = TryExpr::createImplicit(C, sloc, recordGenericSub);

      encodingStmts.push_back(recordGenericSub);
    }
  }

  // -- recordArgument(s)
  {
    auto recordArgumentName = DeclName(C, C.Id_recordArgument,
                                       /*labels=*/{Identifier()});
    if (auto params = thunk->getParameters()) {
      if (params->begin())
      for (auto param : *params) {
        auto argumentName = param->getArgumentName().str();
        LiteralExpr *argumentLabelArg;
        if (argumentName.empty()) {
          argumentLabelArg = new (C) NilLiteralExpr(sloc, implicit);
        } else {
          argumentLabelArg =
              new (C) StringLiteralExpr(argumentName, SourceRange(), implicit);
        }
        auto parameterName = param->getParameterName().str();


        // --- Prepare the RemoteCallArgument<Value> for the argument
        auto argumentVarName = C.getIdentifier("_" + parameterName.str());
        StructDecl *RCA = C.getRemoteCallArgumentDecl();
        VarDecl *callArgVar = VarDeclBuilder(thunk, argumentVarName)
                                  .introducer(VarDecl::Introducer::Let);

        Pattern *callArgPattern = NamedPattern::createImplicit(C, callArgVar);

        auto remoteCallArgumentInitDecl =
            RCA->getDistributedRemoteCallArgumentInitFunction();

        // If the parameter is `some P` / `any P` (or `Optional`) where
        // P is a `@Resolvable protocol`, encode the parameter
        // as the macro-generated `$P` stub type.
        Type paramTy =
            thunk->mapTypeIntoEnvironment(param->getInterfaceType());
        Expr *argumentDeclRefExpr = new (C) DeclRefExpr(
            ConcreteDeclRef(param), dloc, implicit,
            AccessSemantics::Ordinary, paramTy);

        // --- Automatic @Resolvable protocol proxying
        //
        // If @Resolvable protocol parameter, substitute with $P.resolve()'d reference
        // Because sending a `some P` or `any P` means transferring a `$P` on the wire,
        // as the remote peer may not know our concrete P implementation, we need to send the "proxy".
        //
        // This way the remote side will decode it as `$P` proxy, which conforms to `P`,
        // so the `some/any P` parameter is correctly filled in by a `$P` instance on
        // the recipient without ever knowing the concrete type of the sender.
        if (auto resolvableMatch =
                findDistributedResolvableExistentialOrOpaqueProtocol(paramTy)) {
          if (auto *stub = getDistributedResolvableProtocolStubDecl(resolvableMatch.proto)) {
            auto stubInterfaceTy = stub->getDeclaredInterfaceType();
            if (stubInterfaceTy && !stubInterfaceTy->hasError()) {
              // Important! We replace the type of the parameter with `$P`
              paramTy = thunk->mapTypeIntoEnvironment(stubInterfaceTy);

              // --- We then have to make the parameter be actually a `$P`
              // TODO: It would be simpler if we did just create a new `$P`,
              //  but we'd need to allow `self.id = id` inside distributed actors;
              //  Once we allow that, we can just create an instance without this fake resolve.
              {
                // paramRef.id
                auto *paramIdExpr = UnresolvedDotExpr::createImplicit(
                    C, argumentDeclRefExpr, C.Id_id);

                // Get the `system` from the actor that the call is being made on.
                auto *systemRef = new (C) DeclRefExpr(
                    ConcreteDeclRef(systemVar), dloc, implicit);

                // try $P.resolve(id: paramRef.id, using: system)
                // We have enforced in sema that the system must be compatible.
                argumentDeclRefExpr = createDistributedResolveCall(
                    C, stubInterfaceTy, paramIdExpr, systemRef);
              }
            }
          }
        }

        auto boundRCAType =
            NominalType::get(RCA, Type(), {paramTy}, C);
        auto remoteCallArgumentInitDeclRef =
            TypeExpr::createImplicit(boundRCAType, C);

        auto initCallArgArgs = ArgumentList::forImplicitCallTo(
            DeclNameRef(remoteCallArgumentInitDecl->getEffectiveFullName()),
            {
             // label:
             argumentLabelArg,
             // name:
             new (C) StringLiteralExpr(parameterName, SourceRange(), implicit),
             // _ argument:
             argumentDeclRefExpr
            },
            C);

        auto initCallArgCallExpr =
            CallExpr::createImplicit(C, remoteCallArgumentInitDeclRef, initCallArgArgs);

        auto callArgPB = PatternBindingDecl::createImplicit(
            C, StaticSpellingKind::None, callArgPattern, initCallArgCallExpr, thunk);

        encodingStmts.push_back(callArgPB);
        encodingStmts.push_back(callArgVar);

        /// --- Pass the argumentRepr to the recordArgument function
        auto recordArgArgsList = ArgumentList::forImplicitCallTo(
            DeclNameRef(recordArgumentName),
            {new (C) DeclRefExpr(ConcreteDeclRef(callArgVar), dloc, implicit,
                                 AccessSemantics::Ordinary)},
            C);

        auto tryRecordArgExpr = TryExpr::createImplicit(
            C, sloc,
            CallExpr::createImplicit(
                C,
                UnresolvedDotExpr::createImplicit(
                    C,
                    new (C) DeclRefExpr(ConcreteDeclRef(invocationVar), dloc,
                                        implicit, AccessSemantics::Ordinary),
                    recordArgumentName),
                recordArgArgsList));

        encodingStmts.push_back(tryRecordArgExpr);
      }
    }
  }

  // -- recordErrorType
  // Skipped in Embedded
  if (func->hasThrows() && !isEmbeddedSystem) {
    auto recordErrorTypeName = DeclName(C, C.Id_recordErrorType,
                                        /*labels=*/{Identifier()});
    // Error.self
    auto errorDecl = C.getErrorDecl();
    auto *errorTypeExpr = new (C) DotSelfExpr(
        UnresolvedDeclRefExpr::createImplicit(C, errorDecl->getName()), sloc,
        sloc, errorDecl->getDeclaredInterfaceType());

    auto recordArgsList = ArgumentList::forImplicitCallTo(
        DeclNameRef(recordErrorTypeName), {errorTypeExpr}, C);
    auto tryRecordErrorTyExpr = TryExpr::createImplicit(
        C, sloc,
        CallExpr::createImplicit(
            C,
            UnresolvedDotExpr::createImplicit(
                C,
                new (C) DeclRefExpr(ConcreteDeclRef(invocationVar), dloc,
                                    implicit, AccessSemantics::Ordinary),
                recordErrorTypeName),
            recordArgsList));

    encodingStmts.push_back(tryRecordErrorTyExpr);
  }

  // -- recordReturnType
  // Skipped in Embedded
  if (!isVoidReturn && !isEmbeddedSystem) {
    auto recordReturnTypeName = DeclName(C, C.Id_recordReturnType,
                                         /*labels=*/{Identifier()});

    // Result.self
    // Watch out and always map into thunk context
    auto resultType = thunk->mapTypeIntoEnvironment(func->getResultInterfaceType());

    // --- `@Resolvable protocol` result: substitute `$P` for `any/some P`
    if (Type stubTy = getDistributedResolvableProtocolStubType(resultType))
      resultType = thunk->mapTypeIntoEnvironment(stubTy);

    auto *metaTypeRef = TypeExpr::createImplicit(resultType, C);
    auto *resultTypeExpr =
        new (C) DotSelfExpr(metaTypeRef, sloc, sloc, resultType);

    auto recordArgsList = ArgumentList::forImplicitCallTo(
        DeclNameRef(recordReturnTypeName), {resultTypeExpr}, C);
    auto tryRecordReturnTyExpr = TryExpr::createImplicit(
        C, sloc,
        CallExpr::createImplicit(
            C,
            UnresolvedDotExpr::createImplicit(
                C,
                new (C) DeclRefExpr(ConcreteDeclRef(invocationVar), dloc,
                                    implicit, AccessSemantics::Ordinary),
                recordReturnTypeName),
            recordArgsList));

    encodingStmts.push_back(tryRecordReturnTyExpr);
  }

  // -- doneRecording
  {
    DeclName doneRecordingName(C.Id_doneRecording);
    auto argsList =
        ArgumentList::forImplicitCallTo(DeclNameRef(doneRecordingName), {}, C);
    auto tryDoneRecordingExpr = TryExpr::createImplicit(
        C, sloc,
        CallExpr::createImplicit(
            C,
            UnresolvedDotExpr::createImplicit(
                C,
                new (C) DeclRefExpr(ConcreteDeclRef(invocationVar), dloc,
                                    implicit, AccessSemantics::Ordinary,
                                    invocationVar->getInterfaceType()),
                doneRecordingName),
            argsList));

    encodingStmts.push_back(tryDoneRecordingExpr);
  }

  // === Wrap the encoding in a 'do'/'catch' that closes the encoding interval,
  // marking it failed if any of the 'record...' calls threw
  if (isEmbeddedSystem) {
    remoteBranchStmts.append(encodingStmts.begin(), encodingStmts.end());
  } else {
    remoteBranchStmts.push_back(synthesizeTraceEncodeArguments(
        C, sloc, dloc, thunk, encodeIntervalIDVar, encodingStmts));
  }

  // === Prepare the 'RemoteCallTarget'
  // Both thunks of a '@oneway' distributed function set 'isOnewayTarget = true'
  // on the freshly constructed 'RemoteCallTarget', which requires 'var'.
  const bool isOnewayTarget = func->hasDistributedOnewayThunk();
  VarDecl *targetVar =
      VarDeclBuilder(thunk, C.Id_target)
          .introducer(isOnewayTarget ? VarDecl::Introducer::Var
                                     : VarDecl::Introducer::Let)
          .type(remoteCallTargetTy);

  {
    StringLiteralExpr *mangledTargetStringLiteral =
        new (C) StringLiteralExpr(mangledAccessorRecordName,
                                  SourceRange(), implicit);
    // --- let target = RemoteCallTarget(<mangled name>)
    Pattern *targetPattern = NamedPattern::createImplicit(C, targetVar);

    auto remoteCallTargetInitDecl =
        RCT->getDistributedRemoteCallTargetInitFunction();
    auto remoteCallTargetInitDeclRef = UnresolvedDeclRefExpr::createImplicit(
        C, remoteCallTargetInitDecl->getEffectiveFullName());

    auto initTargetExpr = UnresolvedDeclRefExpr::createImplicit(
        C, RCT->getName());
    auto initTargetArgs = ArgumentList::forImplicitCallTo(
        remoteCallTargetInitDeclRef->getName(),
        {mangledTargetStringLiteral}, C);

    auto initTargetCallExpr =
        CallExpr::createImplicit(C, initTargetExpr, initTargetArgs);

    auto targetPB = PatternBindingDecl::createImplicit(
        C, StaticSpellingKind::None, targetPattern, initTargetCallExpr, thunk);

    remoteBranchStmts.push_back(targetPB);
    remoteBranchStmts.push_back(targetVar);

    // --- Mark the target as a '@oneway' target:
    //
    //   target.isOnewayTarget = true
    if (isOnewayTarget) {
      auto *targetRef = new (C) DeclRefExpr(
          ConcreteDeclRef(targetVar), dloc, implicit,
          AccessSemantics::Ordinary);
      auto *propRef = UnresolvedDotExpr::createImplicit(
          C, targetRef, DeclName(C.Id_isOnewayTarget));
      auto *trueExpr = new (C) BooleanLiteralExpr(true, sloc, implicit);
      remoteBranchStmts.push_back(
          new (C) AssignExpr(propRef, sloc, trueExpr, implicit));
    }
  }

  // === Make the 'remoteCall(Void|Oneway)(...)'
  {
    DeclName remoteCallName;
    if (isSyncOneway) {
      remoteCallName = DeclName(C, C.Id_remoteCallOneway,
                                {C.Id_on, C.Id_target, C.Id_invocation});
    } else if (isVoidReturn) {
      remoteCallName =
          DeclName(C, C.Id_remoteCallVoid,
                   {C.Id_on, C.Id_target, C.Id_invocation, C.Id_throwing});
    } else {
      remoteCallName = DeclName(C, C.Id_remoteCall,
                                {C.Id_on, C.Id_target, C.Id_invocation,
                                 C.Id_throwing, C.Id_returning});
    }

    auto systemRemoteCallRef = UnresolvedDotExpr::createImplicit(
        C, new (C) DeclRefExpr(ConcreteDeclRef(systemVar), dloc, implicit),
        remoteCallName);

    SmallVector<Expr *, 5> args;
    // -- on actor: Act
    args.push_back(new (C) DeclRefExpr(selfDecl, dloc, implicit,
                                       swift::AccessSemantics::Ordinary,
                                       selfDecl->getInterfaceType()));
    // -- target: RemoteCallTarget
    args.push_back(new (C) DeclRefExpr(ConcreteDeclRef(targetVar), dloc, implicit,
                                       AccessSemantics::Ordinary,
                                       RCT->getDeclaredInterfaceType()));
    // -- invocation: inout InvocationEncoder
    args.push_back(new (C) InOutExpr(
        sloc,
        new (C) DeclRefExpr(ConcreteDeclRef(invocationVar), dloc, implicit,
                            AccessSemantics::Ordinary),
        Type(), implicit));

    // -- throwing: Err.Type
    // A '@oneway' function cannot throw, so 'remoteCallOneway' has no
    // 'throwing:' parameter.
    if (!isSyncOneway && func->hasThrows()) {
      // Error.self
      auto errorDecl = C.getErrorDecl();
      auto *errorTypeExpr = new (C) DotSelfExpr(
          UnresolvedDeclRefExpr::createImplicit(C, errorDecl->getName()), sloc,
          sloc, errorDecl->getDeclaredInterfaceType());

      args.push_back(errorTypeExpr);
    } else if (!isSyncOneway) {
      // Never.self
      auto neverDecl = C.getNeverDecl();
      auto *neverTypeExpr = new (C) DotSelfExpr(
          UnresolvedDeclRefExpr::createImplicit(C, neverDecl->getName()), sloc,
          sloc, neverDecl->getDeclaredInterfaceType());
      args.push_back(neverTypeExpr);
    }

    // -- returning: Res.Type
    if (!isVoidReturn) {
      // Result.self
      auto resultType =
          func->mapTypeIntoEnvironment(func->getResultInterfaceType());

      // --- `@Resolvable protocol` result: substitute `$P` for `any/some P`
      if (Type stubTy = getDistributedResolvableProtocolStubType(resultType))
        resultType = func->mapTypeIntoEnvironment(stubTy);

      auto *metaTypeRef = TypeExpr::createImplicit(resultType, C);
      auto *resultTypeExpr =
          new (C) DotSelfExpr(metaTypeRef, sloc, sloc, resultType);

      args.push_back(resultTypeExpr);
    }

    assert(args.size() == (isSyncOneway ? 3 : isVoidReturn ? 4 : 5));
    auto remoteCallArgs = ArgumentList::forImplicitCallTo(
        systemRemoteCallRef->getName(), args, C);

    Expr *remoteCallExpr =
        CallExpr::createImplicit(C, systemRemoteCallRef, remoteCallArgs);
    if (!isSyncOneway)
      remoteCallExpr = AwaitExpr::createImplicit(C, sloc, remoteCallExpr);
    remoteCallExpr = TryExpr::createImplicit(C, sloc, remoteCallExpr);
    // Measure the outbound remote-call interval around exactly this call: the
    // wrapper begins the interval, runs the call, then closes it on both the
    // returning and the throwing path and produces its result.
    if (isEmbeddedSystem) {
      remoteBranchStmts.push_back(
          ReturnStmt::createImplicit(C, sloc, remoteCallExpr));
    } else {
      remoteBranchStmts.push_back(wrapTraceRemoteCall(
          C, sloc, dloc, thunk, selfDecl, mangledAccessorRecordName,
          remoteCallExpr, isVoidReturn, remoteBranchStmts));
    }
  }

  // ---------------------------------------------------------------------------
  auto remoteBranchStmt =
      BraceStmt::create(C, sloc, remoteBranchStmts, sloc, implicit);

  // ---------------------------------------------------------------------------
  // === if (isRemote(...) <remote branch> else <local branch>
  auto ifStmt = new (C) IfStmt(sloc, /*condition=*/isRemote,
                               /*then=*/remoteBranchStmt, sloc,
                               /*else=*/localBranchStmt, implicit, C);

  auto body = BraceStmt::create(C, sloc, {ifStmt}, sloc, implicit);
  return {body, /*isTypeChecked=*/false};
}

bool swift::distributedThunkShouldBeNonisolatedNonsending(FuncDecl *func) {
  auto *DC = func->getDeclContext();
  auto *actorNominal = DC->getSelfNominalTypeDecl();
  if (!actorNominal)
    return false;

  auto systemTy = getConcreteReplacementForProtocolActorSystemType(actorNominal);
  if (!systemTy)
    return false;

  auto *systemNominal = systemTy->getNominalDecl();
  if (!systemNominal)
    return false;

  bool isVoidReturn = false;
  if (auto *accessor = dyn_cast<AccessorDecl>(func)) {
    isVoidReturn = accessor->getStorage()
                       ->getValueInterfaceType()
                       ->isVoid();
  } else {
    isVoidReturn = func->getResultInterfaceType()->isVoid();
  }

  return isDistributedActorSystemRemoteCallWitnessNonisolatedNonsending(
      systemNominal, isVoidReturn);
}

/// Attach the correct isolation attributes for a synthesized distributed thunk.
///
/// If the concrete system's `remoteCall` witness is `nonisolated(nonsending)`,
/// emit the thunk as `nonisolated(nonsending)` so isolation is threaded
/// through to `system.remoteCall` without a hop.
///
/// Otherwise fall back to `nonisolated @concurrent`.
static void addDistributedThunkIsolationAttributes(FuncDecl *thunk,
                                                   FuncDecl *originalFunc) {
  if (isa<AccessorDecl>(thunk))
    return;

  auto &C = thunk->getASTContext();

  // The synchronous oneway thunk is plain 'nonisolated': it never hops and
  // runs on the caller's executor. 'nonisolated(nonsending)' and '@concurrent'
  // only apply to 'async' functions.
  if (!thunk->hasAsync()) {
    thunk->addAttribute(NonisolatedAttr::createImplicit(C));
    return;
  }

  if (distributedThunkShouldBeNonisolatedNonsending(originalFunc)) {
    thunk->addAttribute(
        NonisolatedAttr::createImplicit(C, NonIsolatedModifier::NonSending));
  } else {
    thunk->addAttribute(NonisolatedAttr::createImplicit(C));
    if (DeclAttribute::canAttributeAppearOnDecl(DeclAttrKind::Concurrent, thunk))
      thunk->addAttribute(new (C) ConcurrentAttr(/*IsImplicit=*/true));
  }
}

/// Create a new FuncDecl that has the same signature as the passed in func.
/// This is used both to create stub witnesses as well as distributed thunks.
///
/// \param DC The declaration context of the newly created function
static FuncDecl *createSameSignatureDistributedThunkDecl(
    DeclContext *DC, FuncDecl *func,
    DistributedThunkKind kind = DistributedThunkKind::Regular) {
  auto &C = func->getASTContext();

  // --- Prepare generic parameters
  GenericParamList *genericParamList = nullptr;
  if (auto genericParams = func->getGenericParams()) {
    genericParamList = genericParams->clone(DC);
  }

  GenericSignature baseSignature = func->getGenericSignature();

  // --- Prepare parameters
  auto funcParams = func->getParameters();
  SmallVector<ParamDecl*, 2> paramDecls;
  for (unsigned i : indices(*func->getParameters())) {
    auto funcParam = funcParams->get(i);

    auto paramName = funcParam->getParameterName();
    // If internal name is empty it could only mean either
    // `_:` or `x _: ...`, so let's auto-generate a name
    // to be used in the body of a thunk.
    if (paramName.empty()) {
      paramName = C.getIdentifier("p" + llvm::utostr(i));
    }

    auto paramDecl = new (C)
        ParamDecl(SourceLoc(),
                  /*argumentNameLoc=*/SourceLoc(), funcParam->getArgumentName(),
                  /*parameterNameLoc=*/SourceLoc(), paramName, DC);

    paramDecl->setImplicit();
    paramDecl->setSending();
    paramDecl->setSpecifier(funcParam->getSpecifier());
    paramDecl->setInterfaceType(funcParam->getInterfaceType());

    paramDecls.push_back(paramDecl);
  }
  ParameterList *params = ParameterList::create(C, paramDecls);

  FuncDecl *thunk;
  if (auto accessor = dyn_cast<AccessorDecl>(func)) {
    auto accessorThunk = AccessorDecl::createImplicit(
        C, AccessorKind::DistributedGet,
        /*storage=*/accessor->getStorage(),
        /*async=*/true, /*throws=*/true, // since it's a distributed thunk
        /*thrownType=*/TypeLoc::withoutLoc(Type()),
        func->getResultInterfaceType(),
        DC);
    accessorThunk->setParameters(params);
    // An accessor does not have a name; the `var` does though,
    // and we'll be mangling the accessor based on the Storage name (the var)
    thunk = accessorThunk;
  } else {
    // Let's use the name of a 'distributed func'
    DeclName thunkName = func->getName();
    bool isAsync = (kind == DistributedThunkKind::Regular);

    thunk = FuncDecl::createImplicit(
        C, swift::StaticSpellingKind::None,
        thunkName, SourceLoc(),
        /*async=*/isAsync, /*throws=*/true, // since it's a distributed thunk
        /*thrownType=*/Type(),
        genericParamList,
        params, func->getResultInterfaceType(), DC);

    if (func->isOneway())
      thunk->addAttribute(new (C) OnewayAttr(/*IsImplicit=*/true));
  }
  thunk->setSynthesized(true);

  if (isa<ClassDecl>(DC))
    thunk->addAttribute(new (C) FinalAttr(/*isImplicit=*/true));

  thunk->setGenericSignature(baseSignature);
  thunk->copyFormalAccessFrom(func, /*sourceIsParentContext=*/false);

  thunk->setSynthesized(true);
  thunk->setDistributedThunk(true);

  addDistributedThunkIsolationAttributes(thunk, func);

  return thunk;
}

static FuncDecl *createDistributedThunkFunction(
    FuncDecl *func, DistributedThunkKind kind) {
  auto DC = func->getDeclContext();

  FuncDecl *thunk =
      createSameSignatureDistributedThunkDecl(DC, func, kind);
  assert(thunk && "couldn't create a distributed thunk");

  // Protocol requirements don't have bodies.
  if (func->hasBody())
    thunk->setBodySynthesizer(deriveBodyDistributed_thunk, func);

  return thunk;
}

// ==== ----------------------------------------------------------------------
// MARK: 'resolvable proxy adapter' thunk synthesis

/// Synthesize the body of the 'resolvable proxy adapter' thunk.
///
/// This thunk runs on the *recipient* side of a remote call. Its parameters
/// and result are the wire-level proxy stub types (`$P`), whereas the
/// user-declared distributed function deals in `any P` / `some P`. This thunk:
///
///   1. forwards the proxy parameters to the user function -- a `$P` is
///      implicitly erased to `any P` (it conforms to `P`), or bound to a
///      `some P` generic parameter directly;
///   2. invokes the user-declared distributed function on the local actor;
///   3. if the result is a `@Resolvable` `any P` / `some P`, re-creates a
///      proxy `$P` from the returned actor's identity, so a `$P` can be
///      returned over the wire.
///
/// For example, given `distributed func echo(_ g: any P) -> any P`, the
/// synthesized body is roughly:
///
///   nonisolated func echo(_ g: $P) async throws -> $P {
///     let __result = try await self.echo(g)
///     return try $P.resolve(id: __result.id, using: self.actorSystem)
///   }
static std::pair<BraceStmt *, bool>
deriveBodyDistributed_resolvableProxyAdapterThunk(AbstractFunctionDecl *thunk,
                                                  void *context) {
  auto implicit = true;
  ASTContext &C = thunk->getASTContext();

  const SourceLoc sloc = SourceLoc();
  const DeclNameLoc dloc = DeclNameLoc();

  auto func = static_cast<FuncDecl *>(context);
  auto funcDC = func->getDeclContext();
  assert(funcDC->getSelfNominalTypeDecl() &&
         funcDC->getSelfNominalTypeDecl()->isDistributedActor() &&
         "Distributed function must be part of distributed actor");

  auto selfDecl = thunk->getImplicitSelfDecl();
  selfDecl->addAttribute(new (C) KnownToBeLocalAttr(implicit));

  Type returnTy = func->getResultInterfaceType();
  auto isVoidReturn = returnTy->isVoid();

  // --- Build the call to the user-declared distributed function:
  //       try await self.<func>(<forwarded args>)
  //
  // The adapter thunk's `@Resolvable` parameters are typed as the proxy
  // `$P`. Passing a `$P` where the function expects `any P` is an implicit
  // existential erasure (`$P` conforms to `P`); passing it where the
  // function expects `some P` binds that generic parameter to the concrete
  // `$P`. Either way the forward is well-typed.
  Expr *call;
  {
    auto selfRefExpr = new (C) DeclRefExpr(selfDecl, dloc, implicit);

    if (auto accessor = dyn_cast<AccessorDecl>(func)) {
      auto var = accessor->getStorage();
      Expr *localPropertyAccess = new (C) MemberRefExpr(
          selfRefExpr, sloc, ConcreteDeclRef(var), dloc, implicit);
      localPropertyAccess =
          AwaitExpr::createImplicit(C, sloc, localPropertyAccess);
      if (accessor->hasThrows())
        localPropertyAccess =
            TryExpr::createImplicit(C, sloc, localPropertyAccess);
      call = localPropertyAccess;
    } else {
      SmallVector<Expr *, 4> forwardingParams;
      forwardParameters(thunk, forwardingParams);
      auto forwardingArgList = ArgumentList::forImplicitCallTo(
          DeclNameRef(func->getName()), forwardingParams, C);
      auto funcDeclRef = createDistributedTargetRef(C, selfRefExpr, func);

      Expr *localFuncCall =
          CallExpr::createImplicit(C, funcDeclRef, forwardingArgList);
      localFuncCall = AwaitExpr::createImplicit(C, sloc, localFuncCall);
      if (func->hasThrows())
        localFuncCall = TryExpr::createImplicit(C, sloc, localFuncCall);
      call = localFuncCall;
    }
  }

  // --- Does the result need to be adapted back to a proxy `$P`?
  Type resultType =
      thunk->mapTypeIntoEnvironment(func->getResultInterfaceType());
  Type proxyResultTy =
      isVoidReturn ? Type() : getDistributedResolvableProtocolStubType(resultType);

  SmallVector<ASTNode, 4> stmts;
  if (!proxyResultTy) {
    // No proxying of the result needed - return the call result directly.
    auto returnCall = ReturnStmt::createImplicit(C, sloc, call);
    stmts.push_back(returnCall);
  } else {
    // let __result = try await self.<func>(...)
    // The thunk body is entirely synthesized; there are no user-written locals
    // in scope, so the `__result` name cannot collide.
    VarDecl *resultVar = VarDeclBuilder(thunk, C.getIdentifier("__result"))
                             .introducer(VarDecl::Introducer::Let);

    Pattern *resultPattern = NamedPattern::createImplicit(C, resultVar);
    auto resultPB = PatternBindingDecl::createImplicit(
        C, StaticSpellingKind::None, resultPattern, call, thunk);

    stmts.push_back(resultPB);
    stmts.push_back(resultVar);

    // return try $P.resolve(id: __result.id, using: self.actorSystem)
    auto *resultRef =
        new (C) DeclRefExpr(ConcreteDeclRef(resultVar), dloc, implicit);
    auto *resultIdExpr =
        UnresolvedDotExpr::createImplicit(C, resultRef, C.Id_id);

    auto *systemRef = UnresolvedDotExpr::createImplicit(
        C, new (C) DeclRefExpr(selfDecl, dloc, implicit), C.Id_actorSystem);

    Expr *resolveCall = createDistributedResolveCall(
        C, proxyResultTy, resultIdExpr, systemRef);

    auto returnResolve = ReturnStmt::createImplicit(C, sloc, resolveCall);
    stmts.push_back(returnResolve);
  }

  auto body = BraceStmt::create(C, sloc, stmts, sloc, implicit);
  return {body, /*isTypeChecked=*/false};
}

/// Create the 'resolvable proxy adapter' thunk. Its signature matches the
/// user-declared function, except that `@Resolvable` parameters (`any P`
/// or `some P`) and a `@Resolvable` result are replaced by the proxy stub
/// type `$P`.
static FuncDecl *
createDistributedResolvableProxyAdapterThunkDecl(DeclContext *DC,
                                                 FuncDecl *func) {
  auto &C = func->getASTContext();

  // --- Prepare generic parameters.
  //
  // A `some P` parameter rewritten to a concrete `$P` below leaves its
  // generic parameter unused in the thunk's signature; that is intentional
  // and harmless.
  // TODO(distributed): drop the unused generic parameter from the thunk's
  //   signature when its only use was substituted away by the `$P` rewrite.
  GenericParamList *genericParamList = nullptr;
  if (auto genericParams = func->getGenericParams())
    genericParamList = genericParams->clone(DC);

  GenericSignature baseSignature = func->getGenericSignature();

  // --- Prepare parameters
  auto funcParams = func->getParameters();
  SmallVector<ParamDecl *, 2> paramDecls;
  for (unsigned i : indices(*func->getParameters())) {
    auto funcParam = funcParams->get(i);

    auto paramName = funcParam->getParameterName();
    if (paramName.empty())
      paramName = C.getIdentifier("p" + llvm::utostr(i));

    auto paramDecl = new (C)
        ParamDecl(SourceLoc(),
                  /*argumentNameLoc=*/SourceLoc(), funcParam->getArgumentName(),
                  /*parameterNameLoc=*/SourceLoc(), paramName, DC);
    paramDecl->setImplicit();
    paramDecl->setSending();
    paramDecl->setSpecifier(funcParam->getSpecifier());

    // If the parameter is a `@Resolvable` `any P` (existential) or `some P`
    // (opaque / generic) parameter, the wire-level type is the proxy stub
    // `$P`; rewrite the parameter to `$P` in either case.
    Type paramTy = funcParam->getInterfaceType();
    Type mappedParamTy = func->mapTypeIntoEnvironment(paramTy);
    if (Type proxyTy = getDistributedResolvableProtocolStubType(mappedParamTy))
      paramTy = proxyTy;
    paramDecl->setInterfaceType(paramTy);

    paramDecls.push_back(paramDecl);
  }
  ParameterList *params = ParameterList::create(C, paramDecls);

  // --- Prepare the result type, adapting a `@Resolvable` result to `$P`.
  Type resultTy = func->getResultInterfaceType();
  if (Type proxyTy = getDistributedResolvableProtocolStubType(
          func->mapTypeIntoEnvironment(resultTy)))
    resultTy = proxyTy;

  // Synthesize a distinct, stable name so this helper neither collides with
  // the regular distributed thunk nor goes through the distributed-thunk
  // mangling path. The `$` prefix and infix make it unspellable from
  // user code: `$distributedProxyAdapter$<base>`. For a computed property
  // the base is the storage (var) name.
  Identifier baseIdent;
  if (auto *accessor = dyn_cast<AccessorDecl>(func))
    baseIdent = accessor->getStorage()->getBaseIdentifier();
  else
    baseIdent = func->getBaseIdentifier();

  SmallString<64> nameBuf;
  nameBuf += "$distributedProxyAdapter$";
  nameBuf += baseIdent.str();
  DeclName thunkName(C, C.getIdentifier(nameBuf),
                     func->getName().getArgumentNames());

  auto *thunk = FuncDecl::createImplicit(
      C, swift::StaticSpellingKind::None, thunkName, SourceLoc(),
      /*async=*/true, /*throws=*/true,
      /*thrownType=*/Type(), genericParamList, params, resultTy, DC);
  thunk->setSynthesized(true);
  if (func->isOneway())
    thunk->addAttribute(new (C) OnewayAttr(/*IsImplicit=*/true));

  if (isa<ClassDecl>(DC))
    thunk->addAttribute(new (C) FinalAttr(/*isImplicit=*/true));

  thunk->setGenericSignature(baseSignature);
  thunk->copyFormalAccessFrom(func, /*sourceIsParentContext=*/false);
  // TODO(distributed): This thunk should be `nonisolated(nonsending)` so it
  //   runs on the caller's (accessor's) executor, so we avoid an extra hop.
  //   That makes it `@caller_isolated` (an implicit leading
  //   `Builtin.ImplicitActor` parameter), which the hand-built distributed
  //   target accessor in GenDistributed.cpp does not yet pass. Until the
  //   accessor learns that ABI, match the regular distributed thunk's
  //   isolation (`nonisolated` + `@concurrent`).
  thunk->addAttribute(NonisolatedAttr::createImplicit(C));
  thunk->addAttribute(new (C) ConcurrentAttr(/*IsImplicit=*/true));

  return thunk;
}

static FuncDecl *
createDistributedResolvableProxyAdapterThunkFunction(FuncDecl *func) {
  auto DC = func->getDeclContext();

  FuncDecl *thunk = createDistributedResolvableProxyAdapterThunkDecl(DC, func);
  assert(thunk &&
         "couldn't create a distributed resolvable proxy adapter thunk");

  if (func->hasBody())
    thunk->setBodySynthesizer(
        deriveBodyDistributed_resolvableProxyAdapterThunk, func);

  return thunk;
}

/// Determine whether \p func requires a 'resolvable proxy adapter' thunk:
/// it does when it has a `@Resolvable` parameter (`any P` or `some P`) or
/// a `@Resolvable` result, all of which are rewritten to the proxy stub
/// type `$P`.
static bool
distributedTargetNeedsResolvableProxyAdapterThunk(AbstractFunctionDecl *func) {
  // Does the result need a type substitution?
  if (auto *fn = dyn_cast<FuncDecl>(func)) {
    auto resultTy = fn->mapTypeIntoEnvironment(fn->getResultInterfaceType());
    if (getDistributedResolvableProtocolStubType(resultTy))
      return true;
  }

  // Do any of the parameters need type substitution?
  for (auto *param : *func->getParameters()) {
    auto paramTy = func->mapTypeIntoEnvironment(param->getInterfaceType());
    if (getDistributedResolvableProtocolStubType(paramTy))
      return true;
  }

  return false;
}

/******************************************************************************/
/*********************** CODABLE CONFORMANCE **********************************/
/******************************************************************************/

static NormalProtocolConformance*
addDistributedActorCodableConformance(
    ClassDecl *actor, ProtocolDecl *proto) {
  assert(proto->isSpecificProtocol(swift::KnownProtocolKind::Decodable) ||
         proto->isSpecificProtocol(swift::KnownProtocolKind::Encodable));
  auto &C = actor->getASTContext();

  // === Only Distributed actors can gain this implicit conformance
  if (!actor->isDistributedActor()) {
    return nullptr;
  }

  // === Does the actor explicitly conform to the protocol already?
  auto explicitConformance =
      lookupConformance(actor->getInterfaceType(), proto);
  if (!explicitConformance.isInvalid()) {
    // ok, it was conformed explicitly -- let's not synthesize;
    return nullptr;
  }

  // Check whether we can infer conformance at all.
  if (auto *file = dyn_cast<FileUnit>(actor->getModuleScopeContext())) {
    switch (file->getKind()) {
    case FileUnitKind::Source:
      // Check what kind of source file we have.
      if (auto sourceFile = actor->getParentSourceFile()) {
        switch (sourceFile->Kind) {
        case SourceFileKind::Interface:
          return nullptr;

        case SourceFileKind::Library:
        case SourceFileKind::Main:
        case SourceFileKind::MacroExpansion:
        case SourceFileKind::SIL:
        case SourceFileKind::DefaultArgument:
        case SourceFileKind::SyntheticMacro:
          break;
        }
      }
      break;

    case FileUnitKind::Builtin:
    case FileUnitKind::SerializedAST:
    case FileUnitKind::Synthesized:
      // Explicitly-handled modules don't infer Sendable conformances.
      return nullptr;

    case FileUnitKind::ClangModule:
    case FileUnitKind::DWARFModule:
      // Infer conformances for imported modules.
      break;
    }
  } else {
    return nullptr;
  }

  auto conformance = C.getNormalConformance(
      actor->getDeclaredInterfaceType(), proto, actor->getLoc(),
      /*inheritedTypeRepr=*/nullptr, /*dc=*/actor,
      ProtocolConformanceState::Incomplete, ProtocolConformanceOptions());
  conformance->setSourceKindAndImplyingConformance(
      ConformanceEntryKind::Synthesized, nullptr);
  actor->registerProtocolConformance(conformance, /*synthesized=*/true);
  return conformance;
}

// ==== ----------------------------------------------------------------------
// MARK: Embedded '_executeDistributedTarget' synthesis

namespace {

/// Context attached to the body synthesizer
struct EmbeddedDispatchContext {
  ArrayRef<AbstractFunctionDecl *> distributedFuncs;
  /// The actor is a '@Resolvable' stub '$P'
  bool isStub;
};

} // end anonymous namespace

/// Build the body of a single dispatch branch for `distFunc`, matching any of
/// the given mangled thunk names:
///
///   if target.identifierEquals("$e_..._TE") || ... {
///     let p1: T1 = try invocationDecoder.decodeNextArgument()
///     let p2: T2 = try invocationDecoder.decodeNextArgument()
///     let __result = try await self.distFunc(p1, p2)
///     try await resultHandler.onReturn(value: __result)
///     return
///   }
///
/// The errors of every branch are handled by one shared
/// `catch { try await resultHandler.onThrow(error: error) }` around the whole
/// dispatch, see 'buildEmbeddedDispatchOnThrowCatch'
static IfStmt *buildEmbeddedDispatchBranch(
    ASTContext &C, AbstractFunctionDecl *thunk,
    VarDecl *targetVar, VarDecl *invocationDecoderVar,
    VarDecl *resultHandlerVar, AbstractFunctionDecl *distFunc,
    ArrayRef<std::string> mangledThunkNames) {
  const auto implicit = true;
  const SourceLoc sloc = SourceLoc();
  const DeclNameLoc dloc = DeclNameLoc();

  // === Build the target condition
  //
  // target.identifierEquals("<mangled>") || target.identifierEquals(...)
  Expr *eqCheck = nullptr;
  for (auto &mangledThunkName : mangledThunkNames) {
    Expr *mangledLiteral =
        new (C) StringLiteralExpr(C.AllocateCopy(mangledThunkName),
                                  SourceRange(), implicit);

    Expr *nameCheck = CallExpr::createImplicit(
        C,
        UnresolvedDotExpr::createImplicit(
            C, new (C) DeclRefExpr(ConcreteDeclRef(targetVar), dloc, implicit),
            C.getIdentifier("identifierEquals")),
        ArgumentList::createImplicit(
            C, { Argument(sloc, Identifier(), mangledLiteral) }));

    if (!eqCheck) {
      eqCheck = nameCheck;
      continue;
    }
    auto *orOperator = new (C) UnresolvedDeclRefExpr(
        DeclNameRef(C.getIdentifier("||")), DeclRefKind::BinaryOperator,
        DeclNameLoc());
    eqCheck = BinaryExpr::create(C, eqCheck, orOperator, nameCheck,
                                 /*implicit=*/true);
  }

  // === Build the decode args, then invoke the target statements
  SmallVector<ASTNode, 8> thenStmts;

  // --- let pN: T = try invocationDecoder.decodeNextArgument()
  //
  // For `any P` / `some P` parameters where `P` is `@Resolvable`,
  // are replaced with the well-known `$P` stub for a given `P`.
  SmallVector<VarDecl *, 4> decodedParamVars;
  auto *funcParams = distFunc->getParameters();
  for (unsigned i = 0; i < funcParams->size(); ++i) {
    auto *param = funcParams->get(i);
    Type paramTy = distFunc->mapTypeIntoEnvironment(param->getInterfaceType());

    // If `paramTy` is `any P` / `some P` with `@Resolvable`, swap in
    // the stub type `$P`. Otherwise leave unchanged.
    if (Type stubTy = getDistributedResolvableProtocolStubType(paramTy))
      paramTy = stubTy;

    auto paramVarName =
        C.getIdentifier("_arg" + llvm::utostr(i));
    auto *paramVar = new (C) VarDecl(
        /*isStatic=*/false, VarDecl::Introducer::Let, sloc,
        paramVarName, thunk);
    paramVar->setImplicit();
    paramVar->setSynthesized();
    paramVar->setInterfaceType(paramTy);

    // let _arg1: T = ...
    Pattern *paramPattern = TypedPattern::createImplicit(
        C, NamedPattern::createImplicit(C, paramVar, paramTy), paramTy);

    // invocationDecoder.decodeNextArgument()
    auto decodeArgs = ArgumentList::createImplicit(C, {});
    Expr *decodeCall = CallExpr::createImplicit(
        C,
        UnresolvedDotExpr::createImplicit(
            C,
            new (C) DeclRefExpr(ConcreteDeclRef(invocationDecoderVar), dloc,
                                implicit, AccessSemantics::Ordinary),
            C.Id_decodeNextArgument),
        decodeArgs);
    decodeCall = TryExpr::createImplicit(C, sloc, decodeCall);

    auto *paramPB = PatternBindingDecl::createImplicit(
        C, StaticSpellingKind::None, paramPattern, decodeCall, thunk);
    thenStmts.push_back(paramPB);
    thenStmts.push_back(paramVar);

    decodedParamVars.push_back(paramVar);
  }

  // --- try await self.<distFunc>(arg0, arg1, ...)
  auto *funcDecl = cast<FuncDecl>(distFunc);
  Type returnTy = funcDecl->mapTypeIntoEnvironment(
      funcDecl->getResultInterfaceType());
  bool isVoidReturn = returnTy->isVoid();

  auto *selfDecl = thunk->getImplicitSelfDecl();

  SmallVector<Argument, 4> callArgs;
  for (unsigned i = 0; i < funcParams->size(); ++i) {
    auto *param = funcParams->get(i);
    auto *paramVar = decodedParamVars[i];
    callArgs.push_back(
        Argument(sloc, param->getArgumentName(),
                 new (C) DeclRefExpr(ConcreteDeclRef(paramVar), dloc,
                                     implicit)));
  }

  auto *selfDotFunc = createDistributedTargetRef(
      C, new (C) DeclRefExpr(selfDecl, dloc, implicit), funcDecl);
  Expr *funcCall = CallExpr::createImplicit(
      C, selfDotFunc,
      ArgumentList::createImplicit(C, callArgs));
  funcCall = AwaitExpr::createImplicit(C, sloc, funcCall);
  funcCall = TryExpr::createImplicit(C, sloc, funcCall);

  // The call, with onReturn / onReturnVoid
  SmallVector<ASTNode, 4> callStmts;
  if (isVoidReturn) {
    // self.<func>(...)
    callStmts.push_back(funcCall);

    // try await resultHandler.onReturnVoid()
    auto *onReturnVoid =
        UnresolvedDotExpr::createImplicit(
            C, new (C) DeclRefExpr(ConcreteDeclRef(resultHandlerVar), dloc,
                                   implicit),
            C.getIdentifier("onReturnVoid"));
    Expr *onReturnVoidCall = CallExpr::createImplicit(
        C, onReturnVoid, ArgumentList::createImplicit(C, {}));
    onReturnVoidCall = AwaitExpr::createImplicit(C, sloc, onReturnVoidCall);
    onReturnVoidCall = TryExpr::createImplicit(C, sloc, onReturnVoidCall);
    callStmts.push_back(onReturnVoidCall);
  } else {
    // let __result = try await self.<func>(...)
    auto *resultVar = new (C) VarDecl(
        /*isStatic=*/false, VarDecl::Introducer::Let, sloc,
        C.getIdentifier("__result"), thunk);
    resultVar->setImplicit();
    resultVar->setSynthesized();
    resultVar->setInterfaceType(funcDecl->getResultInterfaceType());

    Pattern *resultPattern = NamedPattern::createImplicit(C, resultVar, returnTy);
    auto *resultPB = PatternBindingDecl::createImplicit(
        C, StaticSpellingKind::None, resultPattern, funcCall, thunk);
    callStmts.push_back(resultPB);
    callStmts.push_back(resultVar);

    // --- Emit a resolve if the result was a @Resolvable protocol:
    //     $P.resolve(id: __result.id, using: self.actorSystem)
    Expr *resultArgExpr = new (C) DeclRefExpr(
        ConcreteDeclRef(resultVar), dloc, implicit);
    if (Type stubTy = getDistributedResolvableProtocolStubType(returnTy)) {
      auto *resultIdExpr = UnresolvedDotExpr::createImplicit(
          C, new (C) DeclRefExpr(ConcreteDeclRef(resultVar), dloc, implicit),
          C.Id_id);
      auto *selfSystemExpr = UnresolvedDotExpr::createImplicit(
          C, new (C) DeclRefExpr(selfDecl, dloc, implicit),
          C.Id_actorSystem);
      resultArgExpr = createDistributedResolveCall(
          C, stubTy, resultIdExpr, selfSystemExpr);
    }

    // try await resultHandler.onReturn(value: <__result or $P.resolve(...)>)
    auto *onReturn =
        UnresolvedDotExpr::createImplicit(
            C, new (C) DeclRefExpr(ConcreteDeclRef(resultHandlerVar), dloc,
                                   implicit),
            C.getIdentifier("onReturn"));
    Expr *onReturnCall = CallExpr::createImplicit(
        C, onReturn,
        ArgumentList::createImplicit(
            C, { Argument(sloc, C.getIdentifier("value"), resultArgExpr) }));
    onReturnCall = AwaitExpr::createImplicit(C, sloc, onReturnCall);
    onReturnCall = TryExpr::createImplicit(C, sloc, onReturnCall);
    callStmts.push_back(onReturnCall);
  }
  thenStmts.append(callStmts.begin(), callStmts.end());

  // return
  thenStmts.push_back(ReturnStmt::createImplicit(C, sloc, /*Result=*/nullptr));

  auto *thenBody = BraceStmt::create(C, sloc, thenStmts, sloc, implicit);

  return new (C) IfStmt(sloc, /*Cond=*/eqCheck, /*Then=*/thenBody,
                        /*ElseLoc=*/SourceLoc(), /*Else=*/nullptr,
                        implicit, C);
}

/// Wrap the whole dispatch in
///
///   do { <dispatch> }
///   catch { try await resultHandler.onThrow(error: error); return }
static DoCatchStmt *buildEmbeddedDispatchOnThrowCatch(
    ASTContext &C, AbstractFunctionDecl *thunk, VarDecl *resultHandlerVar,
    ArrayRef<ASTNode> dispatchStmts) {
  const auto implicit = true;
  const SourceLoc sloc = SourceLoc();
  const DeclNameLoc dloc = DeclNameLoc();

  auto *doBody = BraceStmt::create(C, sloc, dispatchStmts, sloc, implicit);

  // catch { try await resultHandler.onThrow(error: error) }
  auto *catchErrorVar = new (C) VarDecl(
      /*isStatic=*/false, VarDecl::Introducer::Let, sloc,
      C.Id_error, thunk);
  catchErrorVar->setImplicit();
  catchErrorVar->setSynthesized();
  catchErrorVar->setInterfaceType(C.getErrorExistentialType());

  Pattern *catchPattern =
      NamedPattern::createImplicit(C, catchErrorVar, C.getErrorExistentialType());

  auto *onThrow =
      UnresolvedDotExpr::createImplicit(
          C, new (C) DeclRefExpr(ConcreteDeclRef(resultHandlerVar), dloc,
                                 implicit),
          C.getIdentifier("onThrow"));
  Expr *onThrowCall = CallExpr::createImplicit(
      C, onThrow,
      ArgumentList::createImplicit(
          C, { Argument(sloc, C.getIdentifier("error"),
                        new (C) DeclRefExpr(ConcreteDeclRef(catchErrorVar), dloc,
                                            implicit)) }));
  onThrowCall = AwaitExpr::createImplicit(C, sloc, onThrowCall);
  onThrowCall = TryExpr::createImplicit(C, sloc, onThrowCall);
  // Return after 'onThrow', so control does not fall out of the do/catch into
  // the "target not found" throw
  auto *catchBody = BraceStmt::create(
      C, sloc,
      { onThrowCall, ReturnStmt::createImplicit(C, sloc, /*Result=*/nullptr) },
      sloc, implicit);

  auto *catchStmt = CaseStmt::createImplicit(
      C, CaseParentKind::DoCatch,
      { CaseLabelItem(catchPattern) },
      catchBody);

  return DoCatchStmt::create(
      thunk, LabeledStmtInfo(), sloc,
      /*throwsLoc=*/sloc, TypeLoc(),
      doBody, { catchStmt }, implicit);
}

/// Body synthesizer for '_executeDistributedTarget'
static std::pair<BraceStmt *, bool>
deriveBodyEmbeddedDistributedReceiveDispatch(AbstractFunctionDecl *thunk,
                                             void *context) {
  auto *ctx = static_cast<EmbeddedDispatchContext *>(context);
  ASTContext &C = thunk->getASTContext();
  const auto implicit = true;
  const SourceLoc sloc = SourceLoc();
  const DeclNameLoc dloc = DeclNameLoc();

  // Calls are only ever executed on local actors, and a stub is never local,
  // so its dispatcher only traps; this is an important codesize saving for Embedded.
  if (ctx->isStub) {
    auto *body = BraceStmt::create(
        C, sloc, { createDistributedStubLocalTrapCall(C, thunk) }, sloc,
        implicit);
    return { body, /*isTypeChecked=*/false };
  }

  auto *params = thunk->getParameters();
  auto *targetParam = params->get(0);
  auto *invocationDecoderParam = params->get(1);
  auto *resultHandlerParam = params->get(2);

  // Mangle each distributed thunk's name exactly once.
  //
  // A '@Resolvable' protocol requirement and the actor's own distributed func
  // that witnesses it are one implementation reached by two target names: the
  // '$P' stub's thunk and the actor's thunk. Give that implementation a single
  // branch matching both names, instead of two branches with identical bodies.
  struct DispatchTarget {
    AbstractFunctionDecl *distFunc;
    SmallVector<std::string, 2> mangledThunkNames;
  };
  SmallVector<DispatchTarget, 8> targets;
  {
    llvm::DenseMap<AbstractFunctionDecl *, unsigned> targetIndex;
    auto *actor = thunk->getDeclContext()->getSelfClassDecl();
    Mangle::ASTMangler mangler(C);
    for (auto *distFunc : ctx->distributedFuncs) {
      auto *funcDecl = cast<FuncDecl>(distFunc);
      auto *thunkFunc = funcDecl->getDistributedThunk();
      if (!thunkFunc)
        continue;
      auto mangled = mangler.mangleDistributedThunk(thunkFunc);

      AbstractFunctionDecl *impl = distFunc;
      if (auto *proto = dyn_cast<ProtocolDecl>(distFunc->getDeclContext())) {
        auto conformance =
            lookupConformance(actor->getDeclaredInterfaceType(), proto);
        if (conformance.isConcrete()) {
          if (auto *witness = dyn_cast_or_null<AbstractFunctionDecl>(
                  conformance.getConcrete()->getWitnessDecl(distFunc))) {
            if (targetIndex.count(witness))
              impl = witness;
          }
        }
      }

      auto found = targetIndex.find(impl);
      if (found != targetIndex.end()) {
        targets[found->second].mangledThunkNames.push_back(std::move(mangled));
        continue;
      }
      targetIndex[impl] = targets.size();
      targets.push_back({impl, {std::move(mangled)}});
    }
  }

  // Targets with a single name are bucketed by its length. A target with
  // several names gets its own branch ahead of the switch, since its names can
  // differ in length.
  llvm::MapVector<unsigned, SmallVector<DispatchTarget *, 4>> byLength;
  SmallVector<DispatchTarget *, 4> multiNameTargets;
  for (auto &target : targets) {
    if (target.mangledThunkNames.size() == 1)
      byLength[target.mangledThunkNames.front().size()].push_back(&target);
    else
      multiNameTargets.push_back(&target);
  }

  SmallVector<ASTNode, 4> bodyStmts;

  // --- switch on target.identifierByteCount
  //
  // A free prefilter: bucketing candidates by mangled-name length turns most
  // of the if-chain into a single jump. 'identifierByteCount' is a stored
  // field read on the underlying span.
  auto *targetIdentifierCount =
      UnresolvedDotExpr::createImplicit(
          C, new (C) DeclRefExpr(ConcreteDeclRef(targetParam), dloc, implicit),
          C.getIdentifier("identifierByteCount"));

  // Build the switch cases
  SmallVector<CaseStmt *, 4> cases;
  for (auto &kv : byLength) {
    unsigned length = kv.first;
    auto &funcs = kv.second;

    SmallVector<ASTNode, 4> caseStmts;
    for (auto *target : funcs) {
      if (auto *ifStmt = buildEmbeddedDispatchBranch(
              C, thunk, targetParam, invocationDecoderParam,
              resultHandlerParam, target->distFunc,
              target->mangledThunkNames)) {
        caseStmts.push_back(ifStmt);
      }
    }
    // Fall through past the if-chain in this case: no break needed in
    // Emit `break` (implicit) by ending the BraceStmt naturally.
    auto *caseBody = BraceStmt::create(C, sloc, caseStmts, sloc, implicit);

    auto *lengthLit =
        IntegerLiteralExpr::createFromUnsigned(C, length, sloc);
    auto *lengthPat = ExprPattern::createImplicit(C, lengthLit, thunk);
    cases.push_back(CaseStmt::createImplicit(
        C, CaseParentKind::Switch, CaseLabelItem(lengthPat), caseBody));
  }

  // Default case: empty body (falls through to the post-switch throw)
  {
    auto *anyPat = AnyPattern::createImplicit(C);
    auto *defaultBody =
        BraceStmt::create(C, sloc, /*Elements=*/{}, sloc, implicit);
    cases.push_back(CaseStmt::createImplicit(
        C, CaseParentKind::Switch, CaseLabelItem::getDefault(anyPat),
        defaultBody));
  }

  auto *switchStmt = SwitchStmt::createImplicit(
      LabeledStmtInfo(), targetIdentifierCount, cases, C);

  SmallVector<ASTNode, 4> dispatchStmts;
  for (auto *target : multiNameTargets) {
    if (auto *ifStmt = buildEmbeddedDispatchBranch(
            C, thunk, targetParam, invocationDecoderParam, resultHandlerParam,
            target->distFunc, target->mangledThunkNames)) {
      dispatchStmts.push_back(ifStmt);
    }
  }
  dispatchStmts.push_back(switchStmt);

  // A dispatcher without targets has nothing that could throw into the catch
  if (targets.empty())
    bodyStmts.append(dispatchStmts.begin(), dispatchStmts.end());
  else
    bodyStmts.push_back(buildEmbeddedDispatchOnThrowCatch(
        C, thunk, resultHandlerParam, dispatchStmts));

  // Fallthrough (no match in any case, or a case's if-chain fell
  // through with no match): throw EmbeddedDistributedTargetNotFound
  auto *targetByteCountForThrow =
      UnresolvedDotExpr::createImplicit(
          C, new (C) DeclRefExpr(ConcreteDeclRef(targetParam), dloc, implicit),
          C.getIdentifier("identifierByteCount"));

  auto *notFoundTypeExpr =
      UnresolvedDeclRefExpr::createImplicit(
          C, C.getIdentifier("EmbeddedDistributedTargetNotFound"));
  auto *notFoundInitArgs =
      ArgumentList::createImplicit(
          C, { Argument(sloc, C.getIdentifier("targetByteCount"),
                        targetByteCountForThrow) });
  Expr *notFoundExpr = CallExpr::createImplicit(C, notFoundTypeExpr,
                                                notFoundInitArgs);
  bodyStmts.push_back(new (C) ThrowStmt(sloc, notFoundExpr));

  auto *body = BraceStmt::create(C, sloc, bodyStmts, sloc, implicit);
  (void)dloc;
  return { body, /*isTypeChecked=*/false };
}

/// Create the `_executeDistributedTarget(target:invocationDecoder:resultHandler:)`
/// instance method declaration on the given distributed actor in Embedded
/// Swift, dispatching by mangled target name to each of the actor's distributed
/// functions. Returns the FuncDecl (with a body synthesizer attached), or null
/// if the actor is not an embedded distributed actor or its actor system type
/// is unavailable.
///
/// The returned decl is NOT added to the actor. The caller (the derived
/// conformance machinery) publishes it as the witness for the
/// `DistributedActor._executeDistributedTarget` requirement, which is what
/// gives it cross-file visibility.
FuncDecl *swift::createEmbeddedDistributedReceiveDispatch(ClassDecl *actor) {
  if (!actor || !actor->isDistributedActor())
    return nullptr;

  auto &C = actor->getASTContext();
  if (!C.LangOpts.hasFeature(Feature::Embedded))
    return nullptr;

  const SourceLoc sloc = SourceLoc();

  // Collect the distributed funcs from the actor.
  llvm::SmallVector<AbstractFunctionDecl *, 4> distributedFuncs;

  // A '@Resolvable' stub '$P' is only ever resolved as a remote reference, so
  // no call is ever executed on it. Its dispatcher only traps,
  // avoid emitting any real branches handling targets for it.
  auto *stubProto = C.get_DistributedActorStubDecl();
  bool isStub = stubProto && llvm::is_contained(actor->getAllProtocols(),
                                                stubProto);

  if (!isStub) {
    for (auto member : actor->getMembers()) {
      if (auto *func = dyn_cast<FuncDecl>(member)) {
        if (func->isDistributed())
          distributedFuncs.push_back(func);
      }
    }
  }

  // Also collect distributed requirements from `@Resolvable` protocols this
  // actor conforms to. The sender's wire target identifier for a call made
  // through a `$P` proxy uses the mangled name of `$P.<method>`'s thunk
  // (the protocol-extension stub), not the concrete actor's method. The
  // dispatch needs to recognize that target string and call `self.<method>`
  // which dynamically resolves to the concrete impl
  auto *distActorProto = C.getDistributedActorDecl();
  if (distActorProto && !isStub) {
    for (auto *inherited : actor->getAllProtocols()) {
      if (inherited == distActorProto)
        continue;
      if (!inherited->inheritsFrom(distActorProto))
        continue;
      // Only include protocols that have a `$P` stub (i.e. `@Resolvable`)
      if (!getDistributedResolvableProtocolStubDecl(inherited))
        continue;
      for (auto *member : inherited->getMembers()) {
        auto *func = dyn_cast<FuncDecl>(member);
        if (!func || !func->isDistributed())
          continue;
        // Include the `$P.<method>` requirement so the receiver matches the
        // wire target identifier of a call that came in through a `$P` proxy
        // (distinct from the concrete actor's own distributed thunk name)
        distributedFuncs.push_back(func);
      }
    }
  }

  // Look up the actor system, then its InvocationDecoder/ResultHandler
  // type witnesses against DistributedActorSystem.
  Type systemTy = getDistributedActorSystemType(actor);
  if (!systemTy || systemTy->hasError())
    return nullptr;

  auto *das = C.getDistributedActorSystemDecl();
  if (!das)
    return nullptr;

  auto *systemNominal = systemTy->getAnyNominal();
  if (!systemNominal)
    return nullptr;

  auto sysConf = lookupConformance(
      systemNominal->getDeclaredInterfaceType(), das);
  if (sysConf.isInvalid())
    return nullptr;

  Type decoderTy =
      sysConf.getTypeWitnessByName(C.getIdentifier("InvocationDecoder"));
  Type handlerTy =
      sysConf.getTypeWitnessByName(C.getIdentifier("ResultHandler"));
  if (!decoderTy || !handlerTy)
    return nullptr;

  auto *RCT = C.getRemoteCallTargetDecl();
  if (!RCT)
    return nullptr;
  Type remoteCallTargetTy = RCT->getDeclaredInterfaceType();

  // Params: target: RemoteCallTarget,
  //         invocationDecoder: inout Self.ActorSystem.InvocationDecoder,
  //         resultHandler: Self.ActorSystem.ResultHandler
  auto *targetParam = ParamDecl::createImplicit(
      C, C.getIdentifier("target"), C.getIdentifier("target"),
      remoteCallTargetTy, actor);

  auto *invocationDecoderParam = ParamDecl::createImplicit(
      C, C.getIdentifier("invocationDecoder"),
      C.getIdentifier("invocationDecoder"),
      decoderTy, actor);
  invocationDecoderParam->setSpecifier(ParamSpecifier::InOut);

  auto *resultHandlerParam = ParamDecl::createImplicit(
      C, C.getIdentifier("resultHandler"), C.getIdentifier("resultHandler"),
      handlerTy, actor);

  auto *paramList = ParameterList::create(
      C, sloc,
      { targetParam, invocationDecoderParam, resultHandlerParam },
      sloc);

  DeclName name(C, C.Id_executeDistributedTarget, paramList);

  auto *funcDecl = FuncDecl::createImplicit(
      C, StaticSpellingKind::None, name, sloc,
      /*async=*/true, /*throws=*/true,
      /*ThrownType=*/Type(),
      /*genericParams=*/nullptr,
      paramList, /*returnType=*/TupleType::getEmpty(C), actor);
  funcDecl->setSynthesized(true);
  funcDecl->copyFormalAccessFrom(actor, /*sourceIsParentContext=*/true);
  // The requirement is `nonisolated(nonsending)`; the witness isolation must
  // match or conformance checking rejects it
  funcDecl->addAttribute(
      NonisolatedAttr::createImplicit(C, NonIsolatedModifier::NonSending));

  // Body synthesizer: emit the if-chain over each distributed func. The func
  // list is copied into the ASTContext bump allocator (stable for the life of
  // the context, no destructor needed) and held as an ArrayRef.
  auto *bodyCtx = C.Allocate<EmbeddedDispatchContext>();
  new (bodyCtx)
      EmbeddedDispatchContext{C.AllocateCopy(distributedFuncs), isStub};
  funcDecl->setBodySynthesizer(
      deriveBodyEmbeddedDistributedReceiveDispatch, bodyCtx);

  return funcDecl;
}

/******************************************************************************/
/******************************************************************************/

static bool canSynthesizeDistributedThunk(AbstractFunctionDecl *distributedTarget) {
  // `distributed` protocol requirements are allowed without additional checks.
  if (isa<ProtocolDecl>(distributedTarget->getDeclContext()))
    return true;

  if (getConcreteReplacementForProtocolActorSystemType(distributedTarget)) {
    return true;
  }

  auto serializationTy =
      getDistributedActorSerializationType(distributedTarget->getDeclContext());
  return !serializationTy->hasError() && !serializationTy->isTypeParameter();
}

/******************************************************************************/
/*********************** SYNTHESIS ENTRY POINTS *******************************/
/******************************************************************************/

FuncDecl *GetDistributedThunkRequest::evaluate(
    Evaluator &evaluator, Originator originator,
    DistributedThunkKind kind) const {
  AbstractFunctionDecl *distributedTarget = nullptr;
  if (auto *storage = dyn_cast<AbstractStorageDecl *>(originator)) {
    if (kind == DistributedThunkKind::Oneway)
      return nullptr;
    if (!storage->isDistributed())
      return nullptr;

    if (auto *var = dyn_cast<VarDecl>(storage)) {
      if (checkDistributedActorProperty(var, /*diagnose=*/false))
        return nullptr;

      distributedTarget = var->getAccessor(AccessorKind::Get);
    } else {
      llvm_unreachable("unsupported storage kind");
    }
  } else {
    distributedTarget = cast<AbstractFunctionDecl *>(originator);
    if (!distributedTarget->isDistributed())
      return nullptr;
    if (kind == DistributedThunkKind::Oneway) {
      auto *fd = dyn_cast<FuncDecl>(distributedTarget);
      if (!fd || !fd->hasDistributedOnewayThunk())
        return nullptr;
    }
  }
  assert(distributedTarget);

  // This evaluation type-check by now was already computed and cached;
  // We need to check in order to avoid emitting a THUNK for a distributed func
  // which had errors; as the thunk then may also cause un-addressable issues and confusion.
  if (swift::checkDistributedFunction(distributedTarget)) {
    return nullptr;
  }

  auto &C = distributedTarget->getASTContext();

  if (!canSynthesizeDistributedThunk(distributedTarget)) {
    return nullptr;
  }

  // If the target function signature has errors, or if it is illegal in other
  // ways, such as e.g. parameters not conforming to SerializationRequirement,
  // we must avoid synthesis of the thunk because it'd also have errors,
  // giving an ugly user experience (errors in implicit code).
  if (distributedTarget->getInterfaceType()->hasError() ||
      (!isa<AccessorDecl>(distributedTarget) &&
       checkDistributedFunction(distributedTarget))) {
    return nullptr;
  }

  if (auto func = dyn_cast<FuncDecl>(distributedTarget)) {
    // not via `ensureDistributedModuleLoaded` to avoid generating a warning,
    // we won't be emitting the offending decl after all.
    if (!C.getLoadedModule(C.Id_Distributed))
      return nullptr;

    // --- Prepare the "distributed thunk" which does the "maybe remote" dance:
    return createDistributedThunkFunction(func, kind);
  }

  llvm_unreachable("Unable to synthesize distributed thunk");
}

FuncDecl *
GetDistributedRecipientResolvableProxyAdapterThunkRequest::evaluate(
    Evaluator &evaluator, Originator originator) const {
  AbstractFunctionDecl *distributedTarget = nullptr;
  if (auto *storage = dyn_cast<AbstractStorageDecl *>(originator)) {
    if (!storage->isDistributed())
      return nullptr;

    if (auto *var = dyn_cast<VarDecl>(storage)) {
      if (checkDistributedActorProperty(var, /*diagnose=*/false))
        return nullptr;

      distributedTarget = var->getAccessor(AccessorKind::Get);
    } else {
      llvm_unreachable("unsupported storage kind");
    }
  } else {
    distributedTarget = cast<AbstractFunctionDecl *>(originator);
    if (!distributedTarget->isDistributed())
      return nullptr;
  }
  assert(distributedTarget);

  // Avoid synthesizing for a target which had errors; mirrors the logic in
  // GetDistributedThunkRequest so we never emit a thunk for an invalid decl.
  if (swift::checkDistributedFunction(distributedTarget)) {
    return nullptr;
  }

  auto &C = distributedTarget->getASTContext();

  if (!canSynthesizeDistributedThunk(distributedTarget)) {
    return nullptr;
  }

  if (distributedTarget->getInterfaceType()->hasError() ||
      (!isa<AccessorDecl>(distributedTarget) &&
       checkDistributedFunction(distributedTarget))) {
    return nullptr;
  }

  if (auto func = dyn_cast<FuncDecl>(distributedTarget)) {
    // not via `ensureDistributedModuleLoaded` to avoid generating a warning,
    // we won't be emitting the offending decl after all.
    if (!C.getLoadedModule(C.Id_Distributed))
      return nullptr;

    // The resolvable proxy adapter thunk is only needed when a parameter or
    // the result is `@Resolvable` `any P` / `some P` and so must be adapted
    // to / from the proxy stub `$P`. Otherwise, the call is made directly.
    if (!distributedTargetNeedsResolvableProxyAdapterThunk(func))
      return nullptr;

    return createDistributedResolvableProxyAdapterThunkFunction(func);
  }

  llvm_unreachable(
      "Unable to synthesize distributed resolvable proxy adapter thunk");
}

static VarDecl *lookupDistributedActorProperty(NominalTypeDecl *decl,
                                               DeclName name) {
  VarDecl *result = nullptr;
  for (auto *ref : decl->lookupDirect(name)) {
    auto *prop = dyn_cast<VarDecl>(ref);
    if (!prop || prop->getDeclContext() != decl)
      continue;

    if (!result) {
      result = prop;
      continue;
    }
    return nullptr;
  }
  return result;
}

VarDecl *
GetDistributedActorIDPropertyRequest::evaluate(Evaluator &evaluator,
                                               NominalTypeDecl *nominal) const {
  // not via `ensureDistributedModuleLoaded` to avoid generating a warning,
  // we won't be emitting the offending decl after all.
  auto &C = nominal->getASTContext();
  if (!C.getLoadedModule(C.Id_Distributed))
    return nullptr;

  if (!isa<ClassDecl>(nominal) || !nominal->isDistributedActor())
    return nullptr;

  // If we're in a deserialized module or swift interface we expect to be able
  // to find this through name lookup.
  if (!nominal->isInSwiftSourceFile())
    return lookupDistributedActorProperty(nominal, C.Id_id);

  // ==== Synthesize and add 'id' property to the actor decl
  VarDecl *propDecl =
      VarDeclBuilder(nominal, C.Id_id).introducer(VarDecl::Introducer::Let);
  propDecl->copyFormalAccessFrom(nominal, /*sourceIsParentContext*/ true);

  // NOTE: The type for this property is lazily computed by
  // `getLazilySynthesizedPattern` when type-checking, which ensures this
  // request does not trigger any semantic requests since it's called by name
  // lookup.
  Pattern *propPat = NamedPattern::createImplicit(C, propDecl);

  PatternBindingDecl *pbDecl = PatternBindingDecl::createImplicit(
      C, StaticSpellingKind::None, propPat, /*InitExpr*/ nullptr, nominal);

  // mark as nonisolated, allowing access to it from everywhere
  propDecl->addAttribute(NonisolatedAttr::createImplicit(C));
  // mark as @_compilerInitialized, since we synthesize the initializing
  // assignment during SILGen.
  propDecl->addAttribute(new (C) CompilerInitializedAttr(/*IsImplicit=*/true));

  // IMPORTANT: The `id` MUST be the first field of any distributed actor,
  // because when we allocate remote proxy instances, we don't allocate memory
  // for anything except the first two fields: id and actorSystem, so they
  // MUST be those fields.
  //
  // Their specific order also matters, because it is enforced this way in IRGen
  // and how we emit them in AST MUST match what IRGen expects or cross-module
  // things could be using wrong offsets and manifest as reading trash memory on
  // id or system accesses.
  nominal->addMember(propDecl, /*hint=*/nullptr, /*insertAtHead=*/true);
  nominal->addMember(pbDecl, /*hint=*/nullptr, /*insertAtHead=*/true);
  return propDecl;
}

VarDecl *GetDistributedActorSystemPropertyRequest::evaluate(
    Evaluator &evaluator, NominalTypeDecl *nominal) const {
  // not via `ensureDistributedModuleLoaded` to avoid generating a warning,
  // we won't be emitting the offending decl after all.
  auto &C = nominal->getASTContext();
  if (!C.getLoadedModule(C.Id_Distributed))
    return nullptr;

  if (!isa<ClassDecl>(nominal) || !nominal->isDistributedActor())
    return nullptr;

  // If we're in a deserialized module or swift interface we expect to be able
  // to find this through name lookup.
  if (!nominal->isInSwiftSourceFile())
    return lookupDistributedActorProperty(nominal, C.Id_actorSystem);

  // ==== Synthesize and add 'actorSystem' property to the actor decl
  VarDecl *propDecl = VarDeclBuilder(nominal, C.Id_actorSystem)
                          .introducer(VarDecl::Introducer::Let);
  propDecl->copyFormalAccessFrom(nominal, /*sourceIsParentContext*/ true);

  // NOTE: The type for this property is lazily computed by
  // `getLazilySynthesizedPattern` when type-checking, which ensures this
  // request does not trigger any semantic requests since it's called by name
  // lookup.
  Pattern *propPat = NamedPattern::createImplicit(C, propDecl);

  PatternBindingDecl *pbDecl = PatternBindingDecl::createImplicit(
      C, StaticSpellingKind::None, propPat, /*InitExpr*/ nullptr, nominal);

  // mark as nonisolated, allowing access to it from everywhere
  propDecl->addAttribute(NonisolatedAttr::createImplicit(C));

  auto idProperty = nominal->getDistributedActorIDProperty();
  // If the id was not yet synthesized, we need to ensure that eventually
  // the order of fields will be: id, actorSystem (because IRGen needs the
  // layouts to match with the AST we produce). We do this by inserting FIRST,
  // and then as the ID gets synthesized, it'll also force FIRST and therefore
  // the order will be okey -- ID and then system.
  auto insertAtHead = idProperty == nullptr;

  // IMPORTANT: The `id` MUST be the first field of any distributed actor.
  // So we find the property and add the system AFTER it using the hint.
  //
  // If the `id` was not synthesized yet, we'll end up inserting at head,
  // but the id synthesis will force itself to be FIRST anyway, so it works out.
  nominal->addMember(propDecl, /*hint=*/idProperty, insertAtHead);
  nominal->addMember(pbDecl, /*hint=*/idProperty, insertAtHead);
  return propDecl;
}

NormalProtocolConformance *GetDistributedActorImplicitCodableRequest::evaluate(
    Evaluator &evaluator, NominalTypeDecl *nominal,
    KnownProtocolKind protoKind) const {
  assert(nominal->isDistributedActor());
  assert(protoKind == KnownProtocolKind::Encodable ||
         protoKind == KnownProtocolKind::Decodable);
  auto &C = nominal->getASTContext();

  // not via `ensureDistributedModuleLoaded` to avoid generating a warning,
  // we won't be emitting the offending decl after all.
  if (!C.getLoadedModule(C.Id_Distributed))
    return nullptr;

  auto classDecl = dyn_cast<ClassDecl>(nominal);
  if (!classDecl) {
    // we only synthesize the conformance for concrete actors
    return nullptr;
  }

  return addDistributedActorCodableConformance(classDecl,
                                               C.getProtocol(protoKind));
}

bool CanSynthesizeDistributedActorCodableConformanceRequest::evaluate(
    Evaluator &evaluator, NominalTypeDecl *actor) const {

  if (actor && !isa<ClassDecl>(actor))
    return false;

  if (!actor->isDistributedActor())
    return false;

  auto systemTy = getConcreteReplacementForProtocolActorSystemType(actor);
  if (!systemTy)
    return false;

  auto *systemNominal = systemTy->getAnyNominal();
  if (!systemNominal)
    return false;

  // A 'distributed actor' cannot be its own actor system; this is diagnosed
  // elsewhere, don't attempt to synthesize the Codable conformance for it
  if (systemNominal->isDistributedActor())
    return false;

  auto idTy = getDistributedActorSystemActorIDType(systemNominal);
  if (!idTy)
    return false;

  return TypeChecker::conformsToKnownProtocol(
             idTy, KnownProtocolKind::Decodable) &&
         TypeChecker::conformsToKnownProtocol(
             idTy, KnownProtocolKind::Encodable);
}

NormalProtocolConformance *
GetDistributedActorAsActorConformanceRequest::evaluate(
    Evaluator &evaluator, ProtocolDecl *distributedActorProto) const {
  auto &ctx = distributedActorProto->getASTContext();
  auto actorProto = ctx.getProtocol(KnownProtocolKind::Actor);

  auto ext = findDistributedActorAsActorExtension(
      distributedActorProto);
  if (!ext)
    return nullptr;

  auto distributedActorAsActorConformance = ctx.getNormalConformance(
      Type(ctx.TheSelfType), actorProto, SourceLoc(),
      /*inheritedTypeRepr=*/nullptr, ext, ProtocolConformanceState::Incomplete,
      ProtocolConformanceOptions());
  // NOTE: Normally we "register" a conformance, but here we don't
  // because we cannot (currently) register them in a protocol,
  // since they do not have conformance tables.

  return distributedActorAsActorConformance;
}
