//===--- Internal-XPC.h - ---------------------------------------*- C++ -*-===//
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

#ifndef LLVM_SOURCEKITD_INTERNAL_XPC_H
#define LLVM_SOURCEKITD_INTERNAL_XPC_H

#include "sourcekitd/Internal.h"

namespace sourcekitd {
namespace xpc {

static constexpr char KeyMsg[] = "msg";
static constexpr char KeyInternalMsg[] = "internal_msg";
static constexpr char KeySemaEditorDelay[] = "semantic_editor_delay";
static constexpr char KeyTracingEnabled[] = "tracing_enabled";
static constexpr char KeyMsgResponse[] = "response";
static constexpr char KeyCancelToken[] = "cancel_token";
static constexpr char KeyCancelRequest[] = "cancel_request";
static constexpr char KeyDisposeRequestHandle[] = "dispose_request_handle";
static constexpr char KeyPlugins[] = "plugins";

enum class Message {
  Initialization,
  Notification,
  UIDSynchronization,
};

} // namespace xpc
} // namespace sourcekitd

#endif
