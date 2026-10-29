// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -emit-sil -o /dev/null -I %t -verify -parse-as-library -target %target-swift-6.2-abi-triple -enable-experimental-feature OnewayCalls %t/main.swift

// REQUIRES: objc_interop
// REQUIRES: concurrency
// REQUIRES: swift_feature_OnewayCalls

// Imported Objective-C methods can be sent to like any other actor isolated
// method, also when a completion handler makes them import as 'async'

//--- module.modulemap
module ProgressKit {
  header "ProgressKit.h"
  export *
}

//--- ProgressKit.h
@import Foundation;

#define MAIN_ACTOR __attribute__((__swift_attr__("@MainActor")))

MAIN_ACTOR
@interface ProgressView : NSObject
- (void)updateProgress:(double)fraction completionHandler:(void (^_Nonnull)(void))completionHandler;
- (void)display;
- (BOOL)isDone;
- (void)reloadWithCompletionHandler:(void (^_Nonnull)(NSError *_Nullable))completionHandler;
@end

//--- main.swift
import ProgressKit

func report(view: ProgressView) {
  // Imported as '@MainActor func updateProgress(_:) async'
  nowait view.updateProgress(0.5)
  nowait view.display()

  // expected-error@+1:3{{'nowait' cannot discard the result of a call to 'isDone()'}}{{3-9=await}}
  nowait view.isDone()

  // Imported as '@MainActor func reload() async throws'
  // expected-error@+1:3{{'nowait' cannot discard error thrown by call to 'reload()'}}{{3-9=await}}
  nowait view.reload()
}
