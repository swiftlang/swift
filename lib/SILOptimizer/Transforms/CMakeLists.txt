target_sources(swiftSILOptimizer PRIVATE
  ARCCodeMotion.cpp
  AccessEnforcementDom.cpp
  AccessEnforcementOpts.cpp
  AccessEnforcementReleaseSinking.cpp 
  AccessEnforcementWMO.cpp
  ArrayCountPropagation.cpp
  COWOpts.cpp
  ConditionForwarding.cpp
  CopyPropagation.cpp
  DeadCodeElimination.cpp
  DeadObjectElimination.cpp
  Devirtualizer.cpp
  DifferentiabilityWitnessDevirtualizer.cpp
  EagerSpecializer.cpp
  GenericSpecializer.cpp
  Outliner.cpp
  AssemblyVisionRemarkGenerator.cpp
  PartialApplySimplification.cpp
  PerformanceInliner.cpp
  PhiArgumentOptimizations.cpp
  SILCodeMotion.cpp
  SILLowerAggregateInstrs.cpp
  SILSROA.cpp
  DestroyAddrHoisting.cpp
  SimplifyCFG.cpp
  StringOptimization.cpp)

