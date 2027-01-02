# Coverage

*For anyone who wants to know which lines and branches of a script ran, and for contributors who change how that is counted.*

<!-- search: istanbul, nyc, lcov, istanbul ignore next, c8, code coverage -->
## Executive Summary

- `--coverage` of `GocciaTestRunner` and `GocciaRunner` counts the statements, lines, branches and functions that run, in the entry file and every module it imports.
- The counts are Istanbul's: `nyc` gives the same ones for the same file.
- `--coverage-format=lcov` and `--coverage-format=json` write a report file for other tools.
- Istanbul's [ignore comments](#ignore-comments) leave code out.

## Definitions

The definitions are **Istanbul's**, not those of any particular runtime: what counts as a statement, a line, a branch or a function, and how each is located and numbered, follow [istanbul-lib-instrument](https://github.com/istanbuljs/istanbuljs/tree/main/packages/istanbul-lib-instrument) (its code visitor), [istanbul-lib-coverage](https://github.com/istanbuljs/istanbuljs/tree/main/packages/istanbul-lib-coverage) (`FileCoverage`, `getLineCoverage`) and the `lcovonly` reporter of [istanbul-reports](https://github.com/istanbuljs/istanbuljs/tree/main/packages/istanbul-reports). Run on a CommonJS file, `nyc` and GocciaScript produce the same `lcov.info` records and the same `statementMap`, `fnMap`, `branchMap`, `s`, `f` and `b`, apart from the `SF:` path (see [Report Path Keys](#report-path-keys)). The instrumenter's [ignore comments](#ignore-comments) leave out the same code. Eval code is not covered.

## Usage

```bash
# Console summary (printed after execution)
./build/GocciaTestRunner tests --coverage

# lcov output (for Codecov, Coveralls, or genhtml)
./build/GocciaTestRunner tests --coverage --coverage-format=lcov --coverage-output=coverage.lcov

# JSON output (Istanbul's coverage map)
./build/GocciaTestRunner tests --coverage --coverage-format=json --coverage-output=coverage.json

# GocciaRunner also supports coverage
./build/GocciaRunner example.js --coverage
```

## What is Tracked

Locations are Babel's: line 1-based, column 0-based (in UTF-16 code units), end column exclusive. A counter runs each time execution reaches its site, so a loop statement's own counter runs once per entry and the statements in its body once per iteration. Istanbul instruments the whole file, so a function that is never called still lists its statements, with 0.

**Statements (`s`, `statementMap`):** one counter for each of

- an expression statement and `break`, `continue`, `debugger`, `return`, `throw`, `try`, `if`, `for`, `for...in`, `for...of` (including `for await`), `while`, `do...while`, `switch`, `with` and labeled statements (each label is a statement of its own);
- the initializer of each declarator that has one, located at the initializer: `let`, `const`, `var`, destructuring and `using` declarations, the declarators of a `for(;;)` head, and exported declarations;
- the value of each class property, located at the value and counted each time the field initializer runs (an instance field once per construction, a static field once);
- an arrow function's concise body, which Istanbul turns into `return <expression>`, located at the expression and counted on each call.

Function and class declarations, blocks, export wrappers, directives (`"use strict"`) and empty statements are not statements.

**Lines (lcov `DA:`):** `FileCoverage.getLineCoverage`. Each statement is taken at its start line, and a line's count is the **most** among the statements that start on it. Only those lines are listed: a line no statement starts on (the closing brace of a block, a blank line, the second line of a multi-line statement) has no record. `LF` is the number of listed lines, `LH` the number with a count above 0. So `const f = () => 1;` called five times from a `for...of` on the next line is `DA:1,5` (the declarator's initializer ran once and the arrow's body five times; the line takes the greater count) and `DA:2,5`.

**Functions (`f`, `fnMap`, lcov `FN:`/`FNDA:`):** every function declaration, function expression, arrow function, class method (the constructor, getters and setters included) and object method (getters and setters included); private methods are not listed, as in Istanbul, and neither are static blocks. `decl` is the identifier's location for a function declaration or expression that has one, otherwise the first character of the node; `loc` is the body; the count is the number of calls (a generator's, when its body first runs). Only a function declaration or expression with an identifier of its own has a name: any other function, an arrow bound to a `const` included, is named `(anonymous_<index>)` by its index in the file's function list, in source order.

**Branches (`b`, `branchMap`, lcov `BRDA:`):** each branch has a type, a `loc` and one location and counter per path.

| Type | Paths |
|------|-------|
| `if` | 2: the consequent (located at the whole `if` statement) and the alternate, which Istanbul counts without an `else` too (the empty block it adds has no location; its counter runs when the test is false) |
| `cond-expr` | 2: the consequent and the alternate of `? :` |
| `binary-expr` | one per leaf of a maximal chain of `&&`, `\|\|` and `??`: nested logical expressions flatten whatever their operator, and parentheses make no difference, so `(a && b) \|\| c` has the leaves `a`, `b` and `c`. A leaf counts how many times it was evaluated |
| `switch` | one per case clause, `default` included: the counter is the clause's first statement, so a fall-through into it counts |
| `default-arg` | 1 per default parameter or destructuring default, counted when the default value is evaluated |

**Parallel runs:** `--jobs=N` does not change any of these numbers. Each worker collects into its own tracker and the counts are added together at the end (statements, branches and functions are matched by location, since each worker meets them in its own order), so every count for a given run is identical whatever `--jobs` is set to.

### Ignore comments

Istanbul's comments leave code out of every count. A line comment works too, as does an [HTML-like comment](language.md#annex-b-web-browser-legacy-features), and a reason may follow: `// istanbul ignore next: only on Windows`.

| Comment | Leaves out |
|---------|------------|
| `/* istanbul ignore next */` | the statement, function, class member, `switch` clause, declarator, default or logical or conditional expression after it, with all it holds; before an operand of `&&`, `\|\|`, `??` or `? :`, also that path of the branch |
| `/* istanbul ignore if */` | the consequent of the `if` statement after it, and its path |
| `/* istanbul ignore else */` | the alternate of the `if` statement after it, and its path |
| `/* istanbul ignore file */` | the file, wherever the comment is in it: no report lists it |

A comment belongs to the outermost piece of syntax that starts right after it, so `f(/* istanbul ignore next */ g(a || b))` leaves out nothing: that is the call of `g`, and Istanbul does not count calls. Nor does `ignore next` before the value of a declarator, a default or a class property, except a function that is a declarator's: put it before the name instead. The comments of `c8` and `v8` are other tools' and are not read.

## Output Formats

| Format | Flag | Description |
|--------|------|-------------|
| Console | `--coverage` | Summary table with statement, line, branch, and function totals printed to stdout after execution; with one file, its source with the count of each line a statement starts on (`!!` marks a listed line that never ran) |
| lcov | `--coverage-format=lcov --coverage-output=<file>` | The `lcovonly` tracefile, in its order: `TN`, `SF`, the `FN` lines, `FNF`, `FNH`, the `FNDA` lines, the `DA` lines, `LF`, `LH`, the `BRDA` lines, `BRF`, `BRH`, `end_of_record`. `BRDA:<line>,<branch>,<path>,<count>` carries the line the branch starts on and the branch's 0-based index in the file, and prints a count of 0 rather than a dash |
| JSON | `--coverage-format=json --coverage-output=<file>` | Istanbul's coverage map: per file, `path`, `statementMap`, `fnMap` (`name`, `decl`, `loc`, `line`), `branchMap` (`type`, `loc`, `locations`, `line`), `s`, `f` and `b`, keyed `"0"`, `"1"`, ... in the order Istanbul numbers its sites (source order, an enclosing site before the ones inside it). The alternate of an `if` without `else` has the empty location `{"start":{},"end":{}}`, as in Istanbul |

## Report Path Keys

Every file gets exactly **one** record per run, under one canonical path,
however it was reached. A file can enter a run by two routes at once — named on
the command line, and imported by another file — and each route knows it by a
different spelling: the command line supplies whatever the user typed, import
resolution produces an absolute path. Keying by the incoming spelling used to
split such a file into two records whose hits were never added together.

The canonical form, applied uniformly to the console summary, the lcov `SF:`
records, and the JSON keys and `"path"` fields:

- **repo-relative** when the file is under a repository root — the nearest
  ancestor directory holding a `.git` entry (a directory in a normal clone, a
  file in a linked worktree or submodule);
- **absolute** when the file is outside any repository;
- **`/` as the separator, on every platform**, including Windows.

Repo-relative is what the consumers want: Codecov matches report paths against
repository paths, so a build machine's absolute paths need a `fixes` mapping
while repo-relative paths match directly, and genhtml resolves relative paths
against its working directory. Forward slashes matter because imports resolve
through FPC's `ExpandFileName` — on Windows the raw paths carry backslashes,
which genhtml and Codecov commonly mishandle in an `SF:` record.

Canonicalization is textual (`ExpandFileName` plus the repo-root trim), so it
does not resolve symlinks: two spellings that differ by a symlinked ancestor —
macOS's `/var` → `/private/var`, say — still produce separate records. Reaching
the same file by two genuinely different real paths is not something normal
entry-plus-import runs do.

Paths with no on-disk backing are identities, not files — `<stdin>`, and
multifile section names such as `<stdin>[part1]` — and are left verbatim. Report
keys are never used to read source: the tracker remembers the native on-disk
path behind each key, so reports still render source when the process runs from
outside the repository.

## JSX Source Map Integration

Coverage of a file with JSX (a `.jsx` or `.tsx` file, or a `.js` or `.mjs` file that holds JSX) names the file's own lines and columns, in every report: lcov's `FN`, `DA` and `BRDA` lines and its totals, the JSON report's locations, and the summary with its line-by-line detail. The JSX transform collapses an element's text and line breaks onto fewer lines and rewrites its columns, so the compiler registers each statement, branch path and function of such a file through the transform's source map (`TGocciaSourceMap.Translate`), when it compiles the file, as it translates the positions of runtime errors and stack frames. A line that holds only JSX text has no statement, so it is no executable line, and every reported line is a line of the file. An imported file and a test file are reported the same way. A file without JSX has no map, so its report is what the parser's positions give.

## Architecture

Coverage is recorded by the interpreter, which counts the sites the compiler marks. With `TGocciaEngine.Coverage` set, `Goccia.Compiler` registers each Istanbul site of a covered source with the thread's `TGocciaCoverageTracker` (`Goccia.Coverage.pas`) and emits a counter instruction at it: `opCovStmt` at a statement (its `C` operand is the statement's index in the file's list), `opCovBranch` at the start of a branch path (`A` the path, `C` the branch) and `opCovFn` at the start of a function's body (`C` the function). Branches are registered with their type, location and the location of every path before their paths are emitted. The instructions do nothing in normal dispatch; with coverage on, `Goccia.VM`'s `Execute` runs every instruction through the coverage hook (`CovStep`), which counts these three. A coverage run takes neither `FastLoop` nor compiled code, and compiles every function eagerly (a lazily compiled function would not list its statements until it was called); without `--coverage` nothing is registered or recorded. No separate build is needed. The lexer keeps the comments of a coverage run, and `Goccia.Coverage.Hints` reads the ignore comments among them. `Goccia.Coverage.IgnoredCode` finds the syntax each one belongs to, as the instrumenter does, and the compiler registers no site that it leaves out. Engine preludes (`<goccia:...>`) and eval code are not covered.

Locations come from the AST's source spans, converted to Babel's. The parser gives an operator expression (a binary or conditional expression, a call, a member access) the span of its operator or last token, so the compiler takes an expression's location as the extent of the node and its operands, parentheses included, as Babel's node covers them.

Data is collected by `TGocciaCoverageTracker`, a per-thread tracker holding, per file, the statement list (location and count), the branches (type, location, path locations and counts) and the functions, each with an index by location so that compiling a site again (the code of a `finally` block, which runs through two paths) finds the same counter. Each file's thread initializes its own instance and, when the file ends, merges it into the run's tracker via `TGocciaCoverageTracker.MergeFrom`, which adds the counts site by site, matched by location, because the indexes differ between threads. The lines, the totals and Istanbul's numbering of the maps are derived when a report is written (`LineCoverage`, `StatementOrder`, `BranchOrder`, `FunctionOrder`). Output formatting is in `Goccia.Coverage.Report.pas`, which writes the locations as they were registered: for a file with JSX they are already the file's own ([JSX Source Map Integration](#jsx-source-map-integration)).
