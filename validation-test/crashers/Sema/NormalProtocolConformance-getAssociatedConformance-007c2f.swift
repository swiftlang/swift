// {"kind":"typecheck","signature":"swift::NormalProtocolConformance::getAssociatedConformance(swift::Type, swift::ProtocolDecl*) const","signatureAssert":"Assertion failed: (!AssociatedConformances[index]), function setAssociatedConformance","signatureNext":"SubstitutionMap::lookupConformance"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a{associatedtype b : IteratorProtocol} extension a{typealias Element =
                                                           b.Element} protocol c
    : a{associatedtype b associatedtype Element} protocol d
    : c{associatedtype Element} protocol e : d struct f : e
