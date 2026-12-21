// {"kind":"typecheck","signature":"swift::constraints::ConstraintSystem::recordKeyPath(swift::KeyPathExpr const*, swift::TypeVariableType*, swift::TypeVariableType*, swift::DeclContext*)","signatureAssert":"Assertion failed: (inserted), function recordKeyPath","signatureNext":"ConstraintGenerator::visitKeyPathExpr"}
// RUN: not --crash %target-swift-frontend -typecheck %s
enum a { func b()->a{switch self{case.c(\ d) e
