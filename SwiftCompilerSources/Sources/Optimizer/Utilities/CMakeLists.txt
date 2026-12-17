# This source file is part of the Swift.org open source project
#
# Copyright (c) 2014 - 2021 Apple Inc. and the Swift project authors
# Licensed under Apache License v2.0 with Runtime Library Exception
#
# See http://swift.org/LICENSE.txt for license information
# See http://swift.org/CONTRIBUTORS.txt for Swift project authors

swift_compiler_sources(Optimizer
  AddressUtils.swift
  BorrowAccessorFixup.swift
  BoxAccessSummary.swift
  ControlFlowUtils.swift
  Devirtualization.swift
  EscapeUtils.swift
  GenericSpecialization.swift
  LifetimeCompletion.swift
  LifetimeDependenceUtils.swift
  LifetimeResolutionUtils.swift
  LocalVariableUtils.swift
  OptUtils.swift
  OwnedToGuaranteedConversion.swift
  OwnershipLiveness.swift
  OwnershipUtilities.swift
  ReachingDebugValues.swift
  SignatureOptimizationUtilities.swift
  Test.swift
)
