// {"extraArgs":["-experimental-skip-non-exportable-decls","-enable-library-evolution"],"kind":"emit-silgen","original":"9820c051","signature":"swift::DeclExportabilityVisitor::visit(swift::Decl const*)","signatureNext":"Decl::isExposedToClients"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -experimental-skip-non-exportable-decls -enable-library-evolution %s
default nonisolated
