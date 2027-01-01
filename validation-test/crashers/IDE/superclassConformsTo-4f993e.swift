// {"kind":"complete","original":"625e1daa","signature":"superclassConformsTo(swift::ClassDecl*, swift::KnownProtocolKind)","signatureAssert":"Assertion failed: (Ptr && \"Cannot dereference a null Type!\"), function operator->","signatureNext":"addImplicitCodingKeys"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
class a<b> final class c: a extension c#^^#: Codable
