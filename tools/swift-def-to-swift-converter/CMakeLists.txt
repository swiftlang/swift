# Runs at build time to generate ASTGen's Swift bindings for diagnostics, and
# is not installed.
add_swift_host_tool(swift-def-to-swift-converter
  swift-def-to-swift-converter.cpp
  SWIFT_COMPONENT no_component
  DOES_NOT_USE_SWIFT
  LLVM_LINK_COMPONENTS support
)
