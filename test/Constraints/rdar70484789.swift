// rdar://70484789
// RUN: %target-typecheck-verify-swift

class Group {
  var managerID: Int?
  var members: [Any]?
}

class Person {}

func test(group: Group) {
  let managerID = group.managerID
  let _: Person? = group.members?.first(where: { ($0 as! Group).managerID == managerID }) // expected-error {{cannot assign value of type 'Any?' to type 'Person?'}}
  // expected-note@-1 {{arguments to generic parameter 'Wrapped' ('Any' and 'Person') are expected to be equal}}
}
