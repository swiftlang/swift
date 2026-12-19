// RUN: %target-swift-emit-ir -parse-as-library -module-name main -verify -Wwarning NonUniqueTypeMetadata %s -enable-experimental-feature Embedded -wmo

// REQUIRES: swift_feature_Embedded

// A same-module downcast is not diagnosed: `@export(interface)` would not
// change how it is compared. rdar://179424428

public protocol WriterProtocol: AnyObject {}
public protocol ResourceWriter: WriterProtocol {}

public final class PSWriterM3Demo: ResourceWriter {
  public init() {}
}

@inline(never)
public func makeWriter() -> any ResourceWriter { PSWriterM3Demo() }

public func sameModuleCast() -> Bool {
  let w = makeWriter()
  return (w as? PSWriterM3Demo) != nil // no warning: same-module cast
}
