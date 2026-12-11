// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-module -module-name Library \
// RUN:     -swift-version 5 -enable-library-evolution \
// RUN:     -o %t/Library.swiftmodule \
// RUN:     -emit-module-interface-path %t/Library.swiftinterface \
// RUN:     %t/Library.swift

/// Verify the interface
// RUN: %FileCheck %s < %t/Library.swiftinterface

/// Verify that we can build from the Library.swiftmodule
// RUN: %target-swift-frontend -typecheck -module-name Client \
// RUN:     -swift-version 5 \
// RUN:     %t/Client.swift -I%t

/// Verify what we can build from a swiftinterface, when swiftmodule was deleted
// RUN: rm %t/Library.swiftmodule
// RUN: %target-swift-frontend -typecheck -module-name Client \
// RUN:     -swift-version 5 \
// RUN:     %t/Client.swift -I%t

/// Nonisolated distributed funcs are guarded by their feature.
// RUN: %if swift_feature_NonisolatedDistributedFunctions %{ %empty-directory(%t/nonisolated) %}
// RUN: %if swift_feature_NonisolatedDistributedFunctions %{ %target-swift-frontend -emit-module -module-name Library -swift-version 5 -enable-library-evolution -enable-experimental-feature NonisolatedDistributedFunctions -D NONISOLATED_DISTRIBUTED_FUNCTIONS -o %t/nonisolated/Library.swiftmodule -emit-module-interface-path %t/nonisolated/Library.swiftinterface %t/Library.swift %}
// RUN: %if swift_feature_NonisolatedDistributedFunctions %{ %FileCheck %s --check-prefix=NONISOLATED < %t/nonisolated/Library.swiftinterface %}
// RUN: %if swift_feature_NonisolatedDistributedFunctions %{ rm %t/nonisolated/Library.swiftmodule %}
// RUN: %if swift_feature_NonisolatedDistributedFunctions %{ %target-swift-frontend -typecheck -module-name Client -swift-version 5 -D NONISOLATED_DISTRIBUTED_FUNCTIONS %t/Client.swift -I%t/nonisolated %}

// REQUIRES: distributed

//--- Library.swift

import Distributed

// CHECK-NOT:  #if compiler(>=5.3) && $Actors
// CHECK:      @available(macOS 13.0, iOS 16.0, watchOS 9.0, tvOS 16.0, *)
// CHECK-NEXT: distributed public actor DA {
@available(SwiftStdlib 5.7, *)
public distributed actor DA {
  // CHECK: @_compilerInitialized nonisolated final public let id: Distributed::LocalTestingDistributedActorSystem.Distributed::ActorID
  // CHECK: nonisolated final public let actorSystem: Library::DA.Library::ActorSystem
  // CHECK: public typealias ActorSystem = Distributed::LocalTestingDistributedActorSystem
  public typealias ActorSystem = LocalTestingDistributedActorSystem

  // CHECK:       public static func resolve(id: Distributed::LocalTestingDistributedActorSystem.Distributed::ActorID, using system: Library::DA.Library::ActorSystem) throws -> Library::DA
  // CHECK:       public typealias ID = Distributed::LocalTestingDistributedActorSystem.Distributed::ActorID
  // CHECK:       public typealias SerializationRequirement = any Swift::Decodable & Swift::Encodable
  // CHECK:       {{@objc deinit|deinit}}
  // CHECK:       nonisolated public var hashValue: Swift::Int {
  // CHECK-NEXT:    get
  // CHECK-NEXT:  }
  // CHECK:       public init(actorSystem system: Library::DA.Library::ActorSystem)
  // CHECK-NEXT:  @_semantics("defaultActor") nonisolated final public var unownedExecutor: _Concurrency::UnownedSerialExecutor {
  // CHECK-NEXT:    get
  // CHECK-NEXT:  }
}

// CHECK-NOT: #if compiler(>=5.3) && $Actors
// CHECK: @available({{.*}})
// CHECK-NEXT: distributed public actor DAG<ActorSystem> where ActorSystem : Distributed::DistributedActorSystem, ActorSystem.SerializationRequirement == any Swift::Decodable & Swift::Encodable {
@available(SwiftStdlib 6.0, *)
public distributed actor DAG<ActorSystem> where ActorSystem: DistributedActorSystem<any Codable> {
  // CHECK:      @_compilerInitialized nonisolated final public let id: ActorSystem.ActorID
  // CHECK:      nonisolated final public let actorSystem: ActorSystem

  // CHECK:      public static func resolve(id: ActorSystem.ActorID, using system: ActorSystem) throws -> Library::DAG<ActorSystem>
  // CHECK:      public typealias ID = ActorSystem.ActorID
  // CHECK:      public typealias SerializationRequirement = any Swift::Decodable & Swift::Encodable
  // CHECK:      {{@objc deinit|deinit}}
  // CHECK:      nonisolated public var hashValue: Swift::Int {
  // CHECK:        get
  // CHECK:      }
  // CHECK:      public init(actorSystem system: ActorSystem)
  // CHECK-NEXT: @_semantics("defaultActor") nonisolated final public var unownedExecutor: _Concurrency::UnownedSerialExecutor {
  // CHECK-NEXT:   get
  // CHECK-NEXT: }
}

// CHECK-NOT: #if compiler(>=5.3) && $Actors
// CHECK:     @available(macOS 13.0, iOS 16.0, watchOS 9.0, tvOS 16.0, *)
// CHECK-NEXT:extension Library::DA : Swift::Encodable {}
// CHECK-NOT: #if compiler(>=5.3) && $Actors
// CHECK:     @available(macOS 13.0, iOS 16.0, watchOS 9.0, tvOS 16.0, *)
// CHECK-NEXT:extension Library::DA : Swift::Decodable {}

#if NONISOLATED_DISTRIBUTED_FUNCTIONS
// NONISOLATED:      distributed public actor Stateless {
@available(SwiftStdlib 6.0, *)
public distributed actor Stateless {
  public typealias ActorSystem = LocalTestingDistributedActorSystem

  // NONISOLATED:      #if compiler(>=5.3) && $AsyncExecutionBehaviorAttributes && $NonisolatedDistributedFunctions
  // NONISOLATED-NEXT: nonisolated(nonsending) distributed public func echo(_ message: Swift::String) async -> Swift::String
  // NONISOLATED-NEXT: #endif
  nonisolated(nonsending) public distributed func echo(_ message: String) async -> String { message }

  // NONISOLATED:      #if compiler(>=5.3) && $NonisolatedDistributedFunctions
  // NONISOLATED-NEXT: nonisolated distributed public func plainEcho(_ message: Swift::String) async -> Swift::String
  // NONISOLATED-NEXT: #endif
  nonisolated public distributed func plainEcho(_ message: String) async -> String { message }
}

// NONISOLATED:      public protocol StatelessProtocol : Distributed::DistributedActor {
// NONISOLATED:      #if compiler(>=5.3) && $AsyncExecutionBehaviorAttributes && $NonisolatedDistributedFunctions
// NONISOLATED-NEXT: nonisolated(nonsending) distributed func echo(_ message: Swift::String) async -> Swift::String
// NONISOLATED-NEXT: #endif
@available(SwiftStdlib 6.0, *)
public protocol StatelessProtocol: DistributedActor {
  nonisolated(nonsending) distributed func echo(_ message: String) async -> String
}
#endif

//--- Client.swift

import Distributed
import Library

@available(SwiftStdlib 6.0, *)
func main() {
  let da: DA? = nil
  _ = da

  let dag: DAG<LocalTestingDistributedActorSystem>? = nil
  _ = dag
}

#if NONISOLATED_DISTRIBUTED_FUNCTIONS
@available(SwiftStdlib 6.0, *)
func callNonisolated(_ s: Stateless, _ p: some StatelessProtocol) async throws {
  _ = try await s.echo("hi")
  _ = try await s.plainEcho("hi")
  _ = try await p.echo("hi")
}
#endif
