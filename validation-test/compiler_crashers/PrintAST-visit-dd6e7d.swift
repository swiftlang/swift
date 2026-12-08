// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"emit-silgen","signature":"(anonymous namespace)::PrintAST::visit(swift::Decl*)","signatureNext":"Decl::print"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a = ()
extension a {
  class func b()
}
