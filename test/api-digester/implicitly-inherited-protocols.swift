// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-module %t/Lib.swift -module-name Lib -enable-library-evolution -emit-abi-descriptor-path %t/Lib.json -o %t/Lib.swiftmodule

// A baseline that lists none of the implicitly inherited protocols, such as
// one from a compiler that predates them, doesn't report them as added.
// RUN: %api-digester -diagnose-sdk -print-module -input-paths %t/PreSwift6Baseline.json -input-paths %t/Lib.json -abi -o %t/pre-swift6-abi.txt
// RUN: %FileCheck %s --check-prefix=PRE-SWIFT6 < %t/pre-swift6-abi.txt
// RUN: %api-digester -diagnose-sdk -print-module -input-paths %t/PreSwift6Baseline.json -input-paths %t/Lib.json -o %t/pre-swift6-api.txt
// RUN: %FileCheck %s --check-prefix=PRE-SWIFT6 < %t/pre-swift6-api.txt

// PRE-SWIFT6-NOT: added inherited protocol {{(Copyable|Escapable|Deinitable|SendableMetatype)}}
// PRE-SWIFT6: Protocol Refines has added inherited protocol Base
// PRE-SWIFT6-NOT: added inherited protocol {{(Copyable|Escapable|Deinitable|SendableMetatype)}}

// A baseline that lists `Copyable` and `Escapable` but not `Deinitable` or
// `SendableMetatype` still diagnoses a protocol that stops suppressing
// `Copyable`, and one that inherits `SendableMetatype` explicitly.
// RUN: %api-digester -diagnose-sdk -print-module -input-paths %t/Swift6Baseline.json -input-paths %t/Lib.json -abi -o %t/swift6-abi.txt
// RUN: %FileCheck %s --check-prefix=SWIFT6 < %t/swift6-abi.txt
// RUN: %api-digester -diagnose-sdk -print-module -input-paths %t/Swift6Baseline.json -input-paths %t/Lib.json -o %t/swift6-api.txt
// RUN: %FileCheck %s --check-prefix=SWIFT6 < %t/swift6-api.txt

// SWIFT6-NOT: added inherited protocol
// SWIFT6: Protocol ExplicitMetatype has added inherited protocol SendableMetatype
// SWIFT6-NOT: added inherited protocol
// SWIFT6: Protocol NoncopyableToCopyable has added inherited protocol Copyable
// SWIFT6-NOT: added inherited protocol

// A baseline from the current compiler diagnoses a protocol that stops
// suppressing `Copyable`.
// RUN: %target-swift-frontend -emit-module %t/Suppressing.swift -module-name Lib -enable-library-evolution -emit-abi-descriptor-path %t/Suppressing.json -o %t/Suppressing.swiftmodule
// RUN: %api-digester -diagnose-sdk -print-module -input-paths %t/Suppressing.json -input-paths %t/Lib.json -abi -o %t/suppressing-abi.txt
// RUN: %FileCheck %s --check-prefix=SUPPRESSING < %t/suppressing-abi.txt
// RUN: %api-digester -diagnose-sdk -print-module -input-paths %t/Suppressing.json -input-paths %t/Lib.json -o %t/suppressing-api.txt
// RUN: %FileCheck %s --check-prefix=SUPPRESSING < %t/suppressing-api.txt

// SUPPRESSING-NOT: added inherited protocol
// SUPPRESSING: Protocol NoncopyableToCopyable has added inherited protocol Copyable
// SUPPRESSING-NOT: added inherited protocol

// So does a baseline whose declarations all suppress `Copyable`, because
// they still list `Escapable`.
// RUN: %target-swift-frontend -emit-module %t/NoncopyableOnly.swift -module-name Lib -enable-library-evolution -emit-abi-descriptor-path %t/NoncopyableOnly.json -o %t/NoncopyableOnly.swiftmodule
// RUN: %target-swift-frontend -emit-module %t/NoncopyableOnlyToCopyable.swift -module-name Lib -enable-library-evolution -emit-abi-descriptor-path %t/NoncopyableOnlyToCopyable.json -o %t/NoncopyableOnlyToCopyable.swiftmodule
// RUN: %api-digester -diagnose-sdk -print-module -input-paths %t/NoncopyableOnly.json -input-paths %t/NoncopyableOnlyToCopyable.json -abi -o %t/noncopyable-only-abi.txt
// RUN: %FileCheck %s --check-prefix=NONCOPYABLE-ONLY < %t/noncopyable-only-abi.txt
// RUN: %api-digester -diagnose-sdk -print-module -input-paths %t/NoncopyableOnly.json -input-paths %t/NoncopyableOnlyToCopyable.json -o %t/noncopyable-only-api.txt
// RUN: %FileCheck %s --check-prefix=NONCOPYABLE-ONLY < %t/noncopyable-only-api.txt

// NONCOPYABLE-ONLY: Protocol Resource has added inherited protocol Copyable

//--- Lib.swift
public protocol Plain {}
public protocol SendableProto: Sendable {}
public protocol NoncopyableToCopyable {}
public protocol StaysNoncopyable: ~Copyable {}
public protocol ExplicitMetatype: SendableMetatype {}
public protocol Base {}
public protocol Refines: Base {}

//--- Suppressing.swift
public protocol Plain {}
public protocol SendableProto: Sendable {}
public protocol NoncopyableToCopyable: ~Copyable {}
public protocol StaysNoncopyable: ~Copyable {}
public protocol ExplicitMetatype: SendableMetatype {}
public protocol Base {}
public protocol Refines: Base {}

//--- NoncopyableOnly.swift
public protocol Resource: ~Copyable {}
public struct Handle: ~Copyable {}

//--- NoncopyableOnlyToCopyable.swift
public protocol Resource {}
public struct Handle: ~Copyable {}

//--- PreSwift6Baseline.json
{
  "ABIRoot": {
    "kind": "Root",
    "name": "Lib",
    "printedName": "Lib",
    "children": [
      {
        "kind": "TypeDecl",
        "name": "Plain",
        "printedName": "Plain",
        "declKind": "Protocol",
        "usr": "s:3Lib5PlainP",
        "mangledName": "$s3Lib5PlainP",
        "moduleName": "Lib"
      },
      {
        "kind": "TypeDecl",
        "name": "SendableProto",
        "printedName": "SendableProto",
        "declKind": "Protocol",
        "usr": "s:3Lib13SendableProtoP",
        "mangledName": "$s3Lib13SendableProtoP",
        "moduleName": "Lib",
        "genericSig": "<τ_0_0 : Swift.Sendable>",
        "sugared_genericSig": "<Self : Swift.Sendable>",
        "conformances": [
          {
            "kind": "Conformance",
            "name": "Sendable",
            "printedName": "Sendable",
            "usr": "s:s8SendableP",
            "mangledName": "$ss8SendableP",
            "isMarkerProtocol": true
          }
        ]
      },
      {
        "kind": "TypeDecl",
        "name": "NoncopyableToCopyable",
        "printedName": "NoncopyableToCopyable",
        "declKind": "Protocol",
        "usr": "s:3Lib21NoncopyableToCopyableP",
        "mangledName": "$s3Lib21NoncopyableToCopyableP",
        "moduleName": "Lib"
      },
      {
        "kind": "TypeDecl",
        "name": "Base",
        "printedName": "Base",
        "declKind": "Protocol",
        "usr": "s:3Lib4BaseP",
        "mangledName": "$s3Lib4BaseP",
        "moduleName": "Lib"
      },
      {
        "kind": "TypeDecl",
        "name": "Refines",
        "printedName": "Refines",
        "declKind": "Protocol",
        "usr": "s:3Lib7RefinesP",
        "mangledName": "$s3Lib7RefinesP",
        "moduleName": "Lib"
      }
    ],
    "json_format_version": 8
  }
}

//--- Swift6Baseline.json
{
  "ABIRoot": {
    "kind": "Root",
    "name": "Lib",
    "printedName": "Lib",
    "children": [
      {
        "kind": "TypeDecl",
        "name": "Plain",
        "printedName": "Plain",
        "declKind": "Protocol",
        "usr": "s:3Lib5PlainP",
        "mangledName": "$s3Lib5PlainP",
        "moduleName": "Lib",
        "conformances": [
          {
            "kind": "Conformance",
            "name": "Escapable",
            "printedName": "Escapable",
            "usr": "s:s9EscapableP",
            "mangledName": "$ss9EscapableP",
            "isMarkerProtocol": true
          },
          {
            "kind": "Conformance",
            "name": "Copyable",
            "printedName": "Copyable",
            "usr": "s:s8CopyableP",
            "mangledName": "$ss8CopyableP",
            "isMarkerProtocol": true
          }
        ]
      },
      {
        "kind": "TypeDecl",
        "name": "SendableProto",
        "printedName": "SendableProto",
        "declKind": "Protocol",
        "usr": "s:3Lib13SendableProtoP",
        "mangledName": "$s3Lib13SendableProtoP",
        "moduleName": "Lib",
        "genericSig": "<τ_0_0 : Swift.Sendable>",
        "sugared_genericSig": "<Self : Swift.Sendable>",
        "conformances": [
          {
            "kind": "Conformance",
            "name": "Escapable",
            "printedName": "Escapable",
            "usr": "s:s9EscapableP",
            "mangledName": "$ss9EscapableP",
            "isMarkerProtocol": true
          },
          {
            "kind": "Conformance",
            "name": "Copyable",
            "printedName": "Copyable",
            "usr": "s:s8CopyableP",
            "mangledName": "$ss8CopyableP",
            "isMarkerProtocol": true
          },
          {
            "kind": "Conformance",
            "name": "Sendable",
            "printedName": "Sendable",
            "usr": "s:s8SendableP",
            "mangledName": "$ss8SendableP",
            "isMarkerProtocol": true
          }
        ]
      },
      {
        "kind": "TypeDecl",
        "name": "NoncopyableToCopyable",
        "printedName": "NoncopyableToCopyable",
        "declKind": "Protocol",
        "usr": "s:3Lib21NoncopyableToCopyableP",
        "mangledName": "$s3Lib21NoncopyableToCopyableP",
        "moduleName": "Lib",
        "conformances": [
          {
            "kind": "Conformance",
            "name": "Escapable",
            "printedName": "Escapable",
            "usr": "s:s9EscapableP",
            "mangledName": "$ss9EscapableP",
            "isMarkerProtocol": true
          }
        ]
      },
      {
        "kind": "TypeDecl",
        "name": "ExplicitMetatype",
        "printedName": "ExplicitMetatype",
        "declKind": "Protocol",
        "usr": "s:3Lib16ExplicitMetatypeP",
        "mangledName": "$s3Lib16ExplicitMetatypeP",
        "moduleName": "Lib",
        "conformances": [
          {
            "kind": "Conformance",
            "name": "Escapable",
            "printedName": "Escapable",
            "usr": "s:s9EscapableP",
            "mangledName": "$ss9EscapableP",
            "isMarkerProtocol": true
          },
          {
            "kind": "Conformance",
            "name": "Copyable",
            "printedName": "Copyable",
            "usr": "s:s8CopyableP",
            "mangledName": "$ss8CopyableP",
            "isMarkerProtocol": true
          }
        ]
      }
    ],
    "json_format_version": 8
  }
}
