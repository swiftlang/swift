// RUN: %target-typecheck-verify-swift -target %target-cpu-apple-macosx11 -swift-version 5 -solver-enable-diagnose-valid-salvage -verify-additional-prefix salvage-
// RUN: %target-typecheck-verify-swift -target %target-cpu-apple-macosx13 -swift-version 5 -solver-enable-diagnose-valid-salvage -verify-additional-prefix nosalvage-
// REQUIRES: objc_interop
// REQUIRES: OS=macosx

import SwiftUI

struct Folder: Identifiable {
  var id: String
  var name: String
}

struct FolderView: View { // expected-salvage-note {{add '@available' attribute to enclosing struct}}
  let folderList: [Folder]
  var currentFolder: String

  var body: some View { // expected-salvage-note {{add '@available' attribute to enclosing property}}
    ForEach(folderList) { folder in
      Text(folder.name).foregroundStyle( // expected-salvage-error {{'foregroundStyle' is only available in macOS 14.0 or newer}}
        // expected-salvage-note@-1 {{add 'if #available' version check}}
        folder.id == currentFolder ? .blue : .secondary)
    }
  }
}

struct MyButtonStyle: PrimitiveButtonStyle {
  @Environment(\.isEnabled)
  private var isEnabled

  func makeBody(configuration: Configuration) -> some View {
    Button(action: configuration.trigger) {
      configuration.label.foregroundStyle(isEnabled ? .white : .secondary)
    }
    .background {  // expected-salvage-error {{type '() -> Color' cannot conform to 'View'}}
      // expected-salvage-note@-1 {{only concrete types such as structs, enums and classes can conform to protocols}}
      // expected-salvage-note@-2 {{required by instance method 'background(_:alignment:)' where 'Background' = '() -> Color'}}
      return Color.clear
    }
  }
}

enum Barn<Animal> {
  case animal(Animal)
}

struct Horse {}

struct Hay {}

func emptyPlaceholder(_ text: Text, _ flag: Bool, _ color: Color, // expected-salvage-note {{add '@available' attribute to enclosing global function}}
                      _ barn: Barn<(hay: Hay, horses: [Horse])>) -> some View {
  return AnyView(
    VStack() {
      text.foregroundStyle(flag ? .secondary : color) // expected-salvage-error {{'foregroundStyle' is only available in macOS 14.0 or newer}}
      // expected-salvage-note@-1 {{add 'if #available' version check}}

      if case let .animal((hay, _)) = barn {  // expected-warning {{immutable value 'hay' was never used; consider replacing with '_' or removing it}}
        EmptyView()
      } else {
        EmptyView()
      }
    }
  )
}
