# crash-reduce

Takes a set of crashing Swift source files, and attempts to produce reduced test cases suitable for adding to the test suite. A simple invocation looks like:

```
./utils/crash-reduce --swift-path /path/to/swift <inputs>...
```

You can either pass the input files directly as arguments, or use `-f` to pass a directory containing the inputs. By default the test cases are added to `validation-test/crashers`, categorized into subdirectories such as `Sema`, `SILGen` and `IDE`. You can pass `-t` to use a different directory, which is not categorized unless you pass `--categorize`. By default the crash signatures are coalesced such that only new signatures are added, you can pass `--ignore-existing` to override this.

By default `crash-reduce` tries a few different frontend invocations to reproduce the crash, if you want to pass an exact set of frontend arguments you can do so after `--`:

```
./utils/crash-reduce --swift-path /path/to/swift <inputs>... -- -typecheck -enable-experimental-feature SomeFeature
```

## Usage

```
OVERVIEW: Reduce crashers into reproducer test cases

USAGE: crash-reduce reduce [<options>] --swift-path <swift-path> [<inputs> ...] -- [<frontend-args> ...]

ARGUMENTS:
  <inputs>                Path(s) to crashers; use '-f' for a directory of crashers
  <frontend-args>         A set of frontend arguments to use for reproducing a frontend crash. If
                          not provided, a default set of arguments will be used.

OPTIONS:
  -f <f>                  Path to a directory containing crashers
  -t <t>                  The target directory to place the reduced crashers
  --categorize/--no-categorize
                          Whether to categorize the output crashers into subdirectories
  --swift-path <swift-path>
                          Path to the Swift compiler to use
  --sdk-path <sdk-path>   Path to the SDK to use. If not set it will be inferred.
  --reprocess             Reprocess all the reproducers in the target directory
  --ignore-existing       Ignore any existing reproducers in the target directory, producing new
                          reproducers
  --quick                 Avoid trying reproducer configurations that are slow
  --check-only            Only check reproducer signatures, don't attempt to reduce or write any test cases
  --rm                    Delete input files on successful reduction
  -h, --help              Show help information.
```
