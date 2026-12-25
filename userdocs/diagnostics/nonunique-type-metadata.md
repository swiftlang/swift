# Non-unique type metadata (NonUniqueTypeMetadata)

In Embedded Swift, the type metadata of a type can be emitted by every module
that uses the type, so a program can contain several copies of the metadata of
the same type. Dynamic casts and metatype comparisons first compare metadata by
address; if the addresses differ and the metadata is not unique, they compare
the types' mangled names instead, which is slower.

The `NonUniqueTypeMetadata` diagnostic group is part of
<doc:performance-hints> and is disabled by default. Enable it with
`-Wwarning NonUniqueTypeMetadata` to identify casts across a module boundary
to a class whose metadata is not unique:

```swift
// Module Lib
public protocol Writer: AnyObject {}
public final class FileWriter: Writer { public init() {} }

// Module App
import Lib
func asFileWriter(_ w: any Writer) -> FileWriter? {
  w as? FileWriter // warning: casting to 'FileWriter' may compare type names at runtime because its type metadata is not unique in embedded Swift; mark 'FileWriter' with '@export(interface)' in its defining module to compare by address
}
```

Marking the class `@export(interface)` in its defining module gives it a single,
unique metadata definition that all modules reference, so the cast only
compares addresses. For a specialization of a generic type, an exported
`@specialized(exported: true)` attribute has the same effect.
