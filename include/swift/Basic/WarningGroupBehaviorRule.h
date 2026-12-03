//===--- WarningGroupBehaviorRule.h -----------------------------*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2024 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_BASIC_WARNINGBEHAVIORRULE_H
#define SWIFT_BASIC_WARNINGBEHAVIORRULE_H

#include "swift/AST/DiagnosticGroups.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/WarningGroupBehavior.h"
#include "llvm/Support/Compiler.h"
#include "llvm/Support/ErrorHandling.h"
#include <string>
#include <variant>
#include <vector>

namespace swift {

/// Describes a rule specifying a value to apply to a warning group or to all
/// warnings.
template <typename ValueType>
class WarningGroupRule {
public:
  WarningGroupRule(ValueType value,
                   std::optional<DiagGroupID> targetGroup = std::nullopt)
    : value(value), targetGroup(targetGroup) {}

  ValueType getValue() const { return value; }

  bool hasGroup() const { return targetGroup.has_value(); }
  DiagGroupID getGroup() const {
    ASSERT(hasGroup());
    return *targetGroup;
  }

private:
  ValueType value;
  std::optional<DiagGroupID> targetGroup;
};

/// Describes a rule how to treat a warning group or all warnings.
using WarningGroupBehaviorRule = WarningGroupRule<WarningGroupBehavior>;

/// Describes a rule specifying whether a warning group is audited.
using WarningGroupAuditRule = WarningGroupRule<bool>;
} // end namespace swift

#endif // SWIFT_BASIC_WARNINGBEHAVIORRULE_H
