# Runs at build time to generate ASTGen's Swift bindings for diagnostics. It is
# installed with the other tools so that a cross-compile can find it in
# SWIFT_NATIVE_SWIFT_TOOLS_PATH when that points at an installed toolchain.
add_swift_host_tool(swift-def-to-swift-converter
  swift-def-to-swift-converter.cpp
  SWIFT_COMPONENT tools
  DOES_NOT_USE_SWIFT
  LLVM_LINK_COMPONENTS support
)
