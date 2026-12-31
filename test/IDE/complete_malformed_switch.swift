// RUN: %batch-code-completion

// https://github.com/swiftlang/swift/issues/95878
struct Message {
  let role: String
  let participantIDs: [Int]
}

func inspect(_ message: Message) {
  let role = switch { message.#^PARAM?check=MEMBERS^# }
}

func inferred(_ messages: [Message]) {
  _ = messages.map { message in
    let role = switch { message.#^INFERRED?check=MEMBERS^# }
    return role
  }
}

func explicit(_ messages: [Message]) {
  _ = messages.map { (message: Message) -> String in
    let role = switch { message.#^EXPLICIT?check=MEMBERS^# }
    return role
  }
}

// MEMBERS-DAG: Decl[InstanceVar]/CurrNominal: role[#String#]
// MEMBERS-DAG: Decl[InstanceVar]/CurrNominal: participantIDs[#[Int]#]
