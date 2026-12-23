// RUN: %batch-code-completion -enable-experimental-feature ProtocolMetatypeExtensions

// REQUIRES: swift_feature_ProtocolMetatypeExtensions

protocol Plugin {
  var name: String { get }
}

extension Plugin.Protocol {
  var searchPaths: [String] { [] }
  func describe() -> String { "" }
}

struct Builtin: Plugin {
  var name: String { "" }
}

protocol LoadablePlugin: Plugin {}

func testProtocolMetatype() {
  Plugin.#^PROTO_META^#
}
// PROTO_META: Begin completions
// PROTO_META-DAG: Decl[InstanceVar]/CurrNominal:      searchPaths[#[String]#]; name=searchPaths
// PROTO_META-DAG: Decl[InstanceMethod]/CurrNominal:   describe({#(self): (any Plugin).Type#})[#() -> String#]; name=describe(:)
// PROTO_META: End completions

func testExistentialInstance(x: any Plugin) {
  x.#^EXISTENTIAL_INST^#
}
// EXISTENTIAL_INST: Begin completions
// EXISTENTIAL_INST-DAG: Decl[InstanceVar]/CurrNominal: name[#String#];
// EXISTENTIAL_INST-NOT: searchPaths
// EXISTENTIAL_INST-NOT: describe
// EXISTENTIAL_INST: End completions

func testConformingMetatype() {
  Builtin.#^CONFORMER_META^#
}
// CONFORMER_META: Begin completions
// CONFORMER_META-NOT: searchPaths
// CONFORMER_META-NOT: describe
// CONFORMER_META: End completions

func testRefiningMetatype() {
  LoadablePlugin.#^REFINING_META^#
}
// REFINING_META: Begin completions
// REFINING_META-NOT: searchPaths
// REFINING_META-NOT: describe
// REFINING_META: End completions
