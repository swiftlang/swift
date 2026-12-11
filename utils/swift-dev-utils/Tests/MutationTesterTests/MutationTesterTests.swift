//===--- MutationTesterTests.swift ----------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import Testing
import MutationTester

private func collect(_ source: String, _ kinds: Set<MutationKind> = Set(MutationKind.allCases)) -> [Mutation] {
  var result = MutationCollector.collect(in: source, file: "test.swift", kinds: kinds)
  for i in result.indices { result[i].id = i + 1 }
  return result
}

private func mutated(_ source: String, _ kind: MutationKind) -> [String] {
  collect(source, [kind]).map { $0.apply(to: source) }
}

private func instrumented(_ source: String, _ kinds: Set<MutationKind> = Set(MutationKind.allCases)) -> String {
  Instrumenter.instrument(source: source, mutations: collect(source, kinds)).text
}

@Suite struct MutationCollectorTests {
  @Test func negateCondition() {
    #expect(mutated("if a < b { f() }", .negateCondition) == ["if !(a < b) { f() }"])
    #expect(mutated("guard let x = y, x.isValid else { return }", .negateCondition) ==
            ["guard let x = y, !(x.isValid) else { return }"])
    #expect(mutated("while !done { step() }", .negateCondition) == [])
    #expect(mutated("let x = c ? 1 : 2", .negateCondition) == ["let x = !(c) ? 1 : 2"])
  }

  @Test func removeNegation() {
    #expect(mutated("if !a.isEmpty { f() }", .removeNegation) == ["if a.isEmpty { f() }"])
  }

  @Test func flipBoolean() {
    #expect(mutated("return true", .flipBooleanLiteral) == ["return false"])
  }

  @Test func replaceOperator() {
    #expect(mutated("let x = a <= b", .replaceBinaryOperator) == ["let x = a < b", "let x = a > b"])
    #expect(mutated("let x = a && b || c", .replaceBinaryOperator) ==
            ["let x = a && b && c", "let x = a || b || c"])
    // String concatenation is not mutated.
    #expect(mutated("let x = \"a\" + b", .replaceBinaryOperator) == [])
  }

  @Test func changeInteger() {
    #expect(mutated("let x = 0", .changeIntegerLiteral) == ["let x = 1"])
    #expect(mutated("let x = 1", .changeIntegerLiteral) == ["let x = 0", "let x = 2"])
    #expect(mutated("let x = 0x10", .changeIntegerLiteral) == ["let x = 17", "let x = 15"])
  }

  @Test func removeCall() {
    #expect(mutated("func f() {\n  a()\n  context.erase(instruction: i)\n}", .removeCall) ==
            ["func f() {\n  \n  context.erase(instruction: i)\n}", "func f() {\n  a()\n  \n}"])
    // A single call in a body could be an implicit return.
    #expect(mutated("func f() -> Int { g() }", .removeCall) == [])
    #expect(mutated("init() {\n  self.init(x: 1)\n  f()\n}", .removeCall) == ["init() {\n  self.init(x: 1)\n  \n}"])
  }

  @Test func rotateSwitchCases() {
    let source = """
      func f(k: Kind) {
        switch k {
        case .a: f()
        case .b, Kind.c: g()
        case .d(let x): h(x)
        case .e where cond: i()
        case 1: j()
        default: break
        }
      }
      """
    #expect(mutated(source, .rotateSwitchCases) == ["""
      func f(k: Kind) {
        switch k {
        case .b, Kind.c: f()
        case 1: g()
        case .d(let x): h(x)
        case .e where cond: i()
        case .a: j()
        default: break
        }
      }
      """])
    #expect(collect(source, [.rotateSwitchCases]).first?.summary ==
            "rotate cases of `switch k`: `.b, Kind.c` -> body of `.a`, `1` -> body of `.b, Kind.c`, " +
            "`.a` -> body of `1`")
    // Less than two payload-less cases.
    #expect(mutated("func f() {\n  switch k { case .a: f() case .b(let x): g(x) }\n}", .rotateSwitchCases) == [])
    // Switch expressions are not mutated.
    #expect(mutated("let x = switch k { case .a: 1 case .b: 2 }", .rotateSwitchCases) == [])
    #expect(mutated("func f() -> Int {\n  switch k { case .a: 1 case .b: 2 }\n}", .rotateSwitchCases) == [])
    #expect(mutated("var x: Int {\n  switch k { case .a: 1 case .b: 2 }\n}", .rotateSwitchCases) == [])
    // But statements are.
    #expect(mutated("func f() {\n  switch k { case .a: f() case .b: g() }\n}", .rotateSwitchCases) ==
            ["func f() {\n  switch k { case .b: f() case .a: g() }\n}"])
    #expect(mutated("func f() -> Int {\n  switch k { case .a: f() case .b: g() }\n  return 0\n}", .rotateSwitchCases) ==
            ["func f() -> Int {\n  switch k { case .b: f() case .a: g() }\n  return 0\n}"])
    #expect(mutated("init() {\n  if c { switch k { case .a: f() case .b: g() } }\n}", .rotateSwitchCases) ==
            ["init() {\n  if c { switch k { case .b: f() case .a: g() } }\n}"])
  }

  @Test func ignoredCode() {
    let source = """
      func f() {
        assert(a < b)
        log("x: \\(x == 1)")
      }
      var description: String { a < b ? "a" : "b" }
      let t = FunctionTest("t") { function, arguments, context in
        if x { print(1) }
      }
      enum E: Int { case a = 1 }
      func g(x: Int) {
        switch x {
          case 0: break
          default: break
        }
      }
      @inlinable func h() -> Bool { true }
      """
    #expect(collect(source) == [])
  }
}

@Suite struct InstrumenterTests {
  @Test func expression() {
    #expect(instrumented("let x = 1", [.changeIntegerLiteral]) ==
            "let x = (mutationTest() == 1 ? (0) : ((mutationTest() == 2 ? (2) : (1))))")
    #expect(instrumented("let x = true", [.flipBooleanLiteral]) ==
            "let x = (mutationTest() == 1 ? (false) : (true))")
  }

  @Test func nested() {
    // Nested mutations are only instrumented in the original branch.
    #expect(instrumented("let x = a < 0", [.replaceBinaryOperator, .changeIntegerLiteral]) ==
            "let x = (mutationTest() == 1 ? (a <= 0) : ((mutationTest() == 2 ? (a > 0) : " +
            "(a < (mutationTest() == 3 ? (1) : (0))))))")
  }

  @Test func condition() {
    #expect(instrumented("if !c { }", [.removeNegation, .negateCondition]) ==
            "if (mutationTest() == 1 ? (c) : (!c)) { }")
    #expect(instrumented("if a == b { }", [.replaceBinaryOperator, .negateCondition]) ==
            "if (mutationTest() == 1 ? (!(a == b)) : ((mutationTest() == 2 ? (a != b) : (a == b)))) { }")
  }

  @Test func removeCall() {
    #expect(instrumented("func f() {\n  a(true)\n  b()\n}") ==
            "func f() {\n  if mutationTest() != 1 { a((mutationTest() == 2 ? (false) : (true))) }\n" +
            "  if mutationTest() != 3 { b() }\n}")
  }

  @Test func rotateSwitchCases() {
    #expect(instrumented("func f() {\n  switch k { case .a: f(true) case .b: g() }\n}",
                         [.rotateSwitchCases, .flipBooleanLiteral]) ==
            "func f() {\n  if mutationTest() == 1 { switch k { case .b: f(true) case .a: g() } } else { " +
            "switch k { case .a: f((mutationTest() == 2 ? (false) : (true))) case .b: g() } }\n}")
  }

  @Test func instrumentedCodeIsValid() {
    let source = """
      func f(_ a: Int, _ b: Int) -> Bool {
        var x = a + 1
        x += 2
        if !(a < b && b >= 0) || x == 3 {
          g(a..<b)
          return true
        }
        repeat { x -= 1 } while x > 0
        switch k {
          case .a: x = 1
          case .b: break
          default: x = 2
        }
        return x != 0 ? false : a * b > 5
      }
      """
    let mutations = collect(source)
    #expect(mutations.count > 20)
    let instr = Instrumenter.instrument(source: source, mutations: mutations)
    #expect(syntaxErrors(in: instr.text).isEmpty)
    // Each mutation appears exactly once.
    for m in mutations {
      #expect(instr.text.ranges(of: "mutationTest() == \(m.id) ").count +
              instr.text.ranges(of: "mutationTest() != \(m.id) ").count == 1)
    }
  }

  @Test func errorAttribution() {
    let source = "let x = a < 0"
    let mutations = collect(source, [.replaceBinaryOperator, .changeIntegerLiteral])
    let instr = Instrumenter.instrument(source: source, mutations: mutations)
    let text = instr.text
    // An error in the literal `1` of mutation 3.
    let literalOffset = text.utf8.count - "1) : (0))))))".utf8.count
    #expect(instr.innermostMutation(containing: literalOffset) == 3)
    // An error in the `>` of mutation 2.
    let opOffset = Array(text.utf8).firstIndex(of: UInt8(ascii: ">"))!
    #expect(instr.innermostMutation(containing: opOffset) == 2)
    #expect(instr.innermostMutation(containing: 0) == nil)
    #expect(instr.originalOffset(forInstrumentedOffset: 4) == 4)
    #expect(instr.offset(line: 1, column: 5) == 4)
  }

  @Test func scopeFinder() {
    let source = "func f() {\n  let c = { 1 }\n  g()\n}\nfunc g() {}"
    // `1` in the closure: closure body statement, closure, pattern binding, statement, function, top-level item.
    #expect(ScopeFinder.enclosingScopes(of: 23, in: source) ==
            [23..<24, 21..<26, 17..<26, 13..<26, 0..<34, 0..<34])
    // `let`: statement, function.
    #expect(ScopeFinder.enclosingScopes(of: 14, in: source) == [13..<26, 0..<34, 0..<34])
    // The end of a function, e.g. for a "missing return" error.
    #expect(ScopeFinder.enclosingScopes(of: 34, in: source) == [0..<34, 0..<34])
    #expect(ScopeFinder.enclosingScopes(of: 35, in: source) == [35..<46, 35..<46])
  }
}

@Suite struct FinderTests {
  @Test func passRegistration() {
    let source = """
      let copySinking = FunctionPass(name: "copy-sinking") { function, context in }
      let other = ModulePass(name: "other-pass", runOther)
      let t = ModulePass(name: "test-" + name, invocation)
      """
    #expect(PassRegistrationFinder.passNames(in: source) == ["copy-sinking", "other-pass"])
  }

  @Test func runLines() {
    let test = """
      // RUN: %target-sil-opt -enable-sil-verify-all %s \\
      // RUN:   -copy-sinking | %FileCheck %s
      sil @f : $@convention(thin) () -> ()
      """
    #expect(runLinesInvoke(pass: "copy-sinking", in: test))
    #expect(!runLinesInvoke(pass: "copy", in: test))
    #expect(!runLinesInvoke(pass: "sil-verify-all", in: "// -sil-verify-all\n"))
    #expect(runLinesInvoke(pass: "simplification", in: "// RUN: %target-sil-opt -simplification=x %s"))
  }
}
