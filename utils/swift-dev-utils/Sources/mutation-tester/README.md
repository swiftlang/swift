# mutation-tester

`mutation-tester` checks how well lit tests cover code in the `SIL` and `Optimizer` modules of
`SwiftCompilerSources`. It does this by intentionally introducing bugs ("mutations") into the source
code and checking if the tests detect them.

All possible mutations of the given source files are tested. A mutation which is not detected by
any test "survives" and is reported.

## How it works

The compiler is built only a single time. Each mutation is inserted into the source as a
conditional, which is enabled with the `-mutation-test=<id>` compiler option, e.g.

```swift
if (mutationTest() == 17 ? (!(a < b)) : ((mutationTest() == 18 ? (a <= b) : (a < b)))) {
```

for a removed call:

```swift
if mutationTest() != 19 { context.erase(instruction: inst) }
```

and for a switch statement with rotated cases:

```swift
if mutationTest() == 20 { switch k { case .b: f() case .a: g() } } else { switch k { case .a: f() case .b: g() } }
```

`mutationTest()` (in `SIL/Utilities/Test.swift`) returns the value of the
`-mutation-test` option (defined in `lib/SIL/Utils/Test.cpp`) (zero by default, i.e. no mutation is active).

The tool:

1. Instruments the source files with all mutations and builds `swift-frontend` with ninja.
   Mutations which don't compile (e.g. `..<` -> `...` where a `Range` is required) are found by
   mapping the compiler errors back to the mutations. These mutations are removed and the
   compiler is built again (usually one or two extra builds are needed).
2. Runs the tests without an active mutation (`mutation_test=0`). Tests which fail are excluded.
3. Runs the tests for each mutation with `lit --param mutation_test=<id>`. The lit config passes
   the option to `sil-opt` (`-mutation-test=<id>`) and to `swift-frontend`/`swiftc`
   (`-Xllvm -mutation-test=<id>`). Several mutations are tested in parallel; each lit run uses
   its own copy of the lit site config, so that the test outputs don't interfere.
4. Restores the original source files and rebuilds `swift-frontend` (unless `--keep-instrumented-sources`
   is used).

## Usage

The tool is run in the swift build directory, or the build directory is specified with `--build-dir`.
It must be a ninja build directory with lit tests configured,
e.g. `build/Ninja-ReleaseAssert+stdlib-Release/swift-macosx-arm64`. The swift sources which are mutated
and tested are the sources of this build directory (`CMAKE_HOME_DIRECTORY` in its `CMakeCache.txt`),
which is not necessarily the swift repository containing this tool.

Test an optimization pass:

```sh
cd <build-dir>
<swift>/utils/mutation-tester --pass copy-sinking
```

With `--pass` the tool mutates all source files which register the pass
(`FunctionPass(name: "copy-sinking")`/`ModulePass(...)`) and runs all tests in
`test/SILOptimizer` which contain `RUN: ... -copy-sinking`.

Test arbitrary source files with arbitrary tests:

```sh
<swift>/utils/mutation-tester --build-dir <build-dir> \
    --file Utilities/OptUtils.swift \
    --test SILOptimizer/simplify_load.sil --test SILOptimizer/cse.sil
```

`--file` and `--test` can be specified multiple times and can be combined with `--pass`.
Relative file paths are resolved against the current directory, the swift directory
(e.g. `SwiftCompilerSources/Sources/SIL/Utilities/WalkUtils.swift`), `SwiftCompilerSources/Sources`
(e.g. `SIL/Utilities/WalkUtils.swift`) or the Optimizer directory (e.g. `Utilities/OptUtils.swift`),
relative test paths against the current directory or the swift `test` directory. A `test/` or
`validation-test/` prefix selects the test suite, e.g. `--test validation-test/SILOptimizer/x.swift`.
A test can also be a directory. Only files of the SIL and Optimizer modules can be mutated, because
`mutationTest()` is defined in the SIL module.

Useful options:

* `--list`: Only show the source files, tests and all mutations with their ids. Nothing is built or run.
* `--lines <first>-<last>`: Only mutate lines in this range, e.g. a single function.
* `--mutation <id>`: Only test specific mutations (can be repeated), e.g. to re-check a surviving mutation.
* `--kind <kind>`: Only apply specific kinds of mutations (can be repeated).
* `--include-swift-tests`: With `--pass`, also use `*.swift` tests, not only `*.sil` tests.
* `-j <n>`: The number of mutations tested in parallel.
* `--report <file.json>`: Write a JSON report containing all results.
* `--keep-instrumented-sources`: Don't restore the source files and don't rebuild the compiler at the end,
  e.g. to look at the instrumented code or to try single mutations manually.
* `--restore-sources`: Restore source files which were left instrumented by a previous run (e.g. with
  `--keep-instrumented-sources`), rebuild the compiler and exit. A normal run also restores such files
  at its start.

The exit code is 1 if a mutation survived.

To try a single mutation manually with an instrumented compiler (after `--keep-instrumented-sources`),
run lit with `--param mutation_test=<id>`, or pass `-mutation-test=<id>` to `sil-opt` or
`-Xllvm -mutation-test=<id>` to `swift-frontend`.

## Mutations

| Kind | Example |
|---|---|
| `negate-condition` | `if c {` → `if !(c) {` (also `guard`, `while`, `repeat-while`, `?:`) |
| `remove-negation` | `!x` → `x` |
| `flip-boolean` | `true` → `false` |
| `replace-operator` | `<` → `<=` / `>`, `==` → `!=`, `&&` → `\|\|`, `+` → `-`, `..<` → `...`, ... |
| `change-integer` | `0` → `1`, `1` → `0` / `2`, `n` → `n+1` / `n-1` |
| `remove-call` | removes a statement like `context.erase(instruction: inst)` |
| `rotate-switch-cases` | `case .a: f()  case .b: g()  case .c: h()` → `case .b: f()  case .c: g()  case .a: h()` |

`rotate-switch-cases` only rotates the labels of payload-less cases (like `.a`, `E.a`, a constant or
a literal). Cases with payloads, `where` clauses and `default` stay in place. Only switch statements are
mutated, not switch expressions.

Code which doesn't affect the generated SIL is not mutated: `assert`, `precondition`,
`fatalError`, `log`, `print`, `description`/`debugDescription` properties, `verify` functions,
`FunctionTest`/`ModuleTest` closures, attributes and `#if` blocks.

Not every surviving mutation is a missing test. For example, a mutation can be equivalent to the
original code, or it may only affect compile time. Surviving mutations need to be reviewed manually.

## Robustness

* The instrumented source files are always restored (unless `--keep-instrumented-sources` is used):
  at the end, on Ctrl-C/SIGTERM, and, if the tool is killed hard, at the next start via a journal in
  `<build-dir>/.mutation-tester-journal`. With `--keep-instrumented-sources` the files are not
  restored on Ctrl-C either; restore them with `--restore-sources`.
* A test timeout (default: 5x the baseline test time, at least 10 s) counts as a detected bug,
  e.g. an infinite loop.
* In an interactive terminal the progress is shown as a progress bar and only surviving mutations are
  printed while testing. Otherwise (e.g. when the output is piped to a file) the result of each
  mutation is printed.
* Build and test logs are kept in a log directory (printed at the start, or set with `--log-dir`).
