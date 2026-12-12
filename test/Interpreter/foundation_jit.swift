// RUN: %swift_driver %s
//
// REQUIRES: swift_interpreter

import Foundation

let date = Date()
let printable: any CustomStringConvertible = date
precondition(!printable.description.isEmpty)
