// {"kind":"complete","original":"b3885d22","signature":"(anonymous namespace)::TypePrinter::printParentType(swift::Type)","signatureAssert":"Assertion failed: (!hasTypeParameter() && \"already have an interface type\"), function mapTypeOutOfEnvironment","signatureNext":"TypePrinter::printArchetypeCommon"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a {
associatedtype b
var c: b
class d<e>: a {
class f<e, g>: d<e> struct h<i: d<e>, e{
init(j: i)
k<l>(e -> l) -> some a
}
m<i: f<String, Int>=n>(
node: i) {
var o = h(j: node
let p = o.k { $0.count }
p#^^#
