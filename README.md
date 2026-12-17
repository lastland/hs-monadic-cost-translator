# Haskell Cost-Monadic Translator

`cost-translate` is the proof-of-concept automated translator discussed in Section 7
("Automating the translation") of *QuickChecking the Cost of Laziness over Infinite
Structures* (Xing Li, Yao Li, Peter Schachte, and Christine Rizkallah). Given a single
pure Haskell module, it generates a `MemoristANT` module containing translated
functions, representation (`*T`) and demand (`*D`) datatypes,
`Repr`/`Demand`/`DemandArb` instances, and budget-bounded QuickCheck demand generators
and shrinkers.

## Artifact Scope

The paper's framework spans three components:

- **This repository (`cost-translate`)**: the automated Haskell-to-`MemoristANT`
  translator, checked-in example translations ([`examples/`](examples)), and the
  translator's validation suites. As noted in Section 7 of the paper, none of the paper's
  core contributions depend on this tool; the paper's manual case studies were developed
  independently and used here as examples and test cases.
- **Pinned runtime ([`hs-pbt/`](hs-pbt) Git submodule)**: the `MemoristANT` runtime
  library and the paper's original handwritten QuickCheck case studies (Sections 3, 5,
  and 6, including Okasaki's banker's queue; see [`hs-pbt/README.md`](hs-pbt/README.md)).
- **Rocq formalization (Section 4)**: maintained separately outside this repository.

## Requirements and Dependencies

- **Platform and hardware**: Standard commodity CPU and RAM (no GPU or special
  hardware). CI validates on Linux (`ubuntu-24.04`), and local workflows run on Linux
  and macOS.
- **Network**: The first build requires network access to fetch the `hs-pbt/` submodule
  and download Stackage `lts-24.22` and Hackage packages.
- **Core tools (building and using `cost-translate`, running `examples/`)**:
  - **Git** (for the pinned `hs-pbt/` submodule).
  - **Stack** ([`stack.yaml`](stack.yaml) automatically provisions Stackage `lts-24.22`
    and Hackage dependencies, including `QuickCheck`).
  - **GHC `9.10.3`**: `cost-translate` links against GHC's internal compiler API
    (`ghc == 9.10.3` in [`cost-translate.cabal`](cost-translate.cabal)), so other GHC
    versions are unsupported. Plain `stack build` can install GHC `9.10.3` automatically;
    `scripts/validate.sh` requires it to be installed already (via
    [`ghcup`](https://www.haskell.org/ghcup/) or Stack).
  - **`make`** (for regenerating and checking `examples/`).

Full artifact validation uses additional tools depending on the command:

| Validation command | Required tools |
| :--- | :--- |
| `sh scripts/validate.sh integration` | Git, GHC `9.10.3`, Stack, pinned `hs-pbt/` |
| `sh scripts/validate.sh reference` | Git, GHC `9.10.3`, Stack, pinned `hs-pbt/`, Python 3, `make`, HLint (any version locally; CI enforces `3.10`) |
| `sh scripts/validate.sh` *(source checks & runtime-free tests; no Stack or `hs-pbt/`)* | Git, GHC `9.10.3`, Cabal (`>= 3.0`), Python 3, `make`, plus the tools pinned in [`scripts/source-policy.json`](scripts/source-policy.json) (`fourmolu 0.21.0.0`, `ShellCheck 0.11.0`, and `hlint`) |

Set `GHC`, `HLINT`, `FOURMOLU`, or `SHELLCHECK` to select explicit executables, and run
`sh scripts/validate.sh --check-compiler` to verify GHC `9.10.3` discovery before
running validation (see [`docs/source-policy.md`](docs/source-policy.md)).

## Getting Started

From the repository root, initialize the runtime submodule, build the runtime and
translator, translate [`examples/Basic.hs`](examples/Basic.hs) (`double x = x + x`),
and open the generated module in GHCi:

```sh
git submodule sync -- hs-pbt
git submodule update --init -- hs-pbt
stack build MemoristANT:lib cost-translate:exe:cost-translate

work=$(mktemp -d)
stack exec -- cost-translate examples/Basic.hs "$work/Generated.hs"
stack exec -- ghci -ignore-dot-ghci -v0 -package MemoristANT -package QuickCheck \
    -i -i"$work" "$work/Generated.hs"
```

Building the external `hs-pbt/` (`MemoristANT:lib`) package may emit compiler warnings;
this is expected (`stack.yaml` scopes `-Wall -Werror` to `cost-translate` test targets
only). `cost-translate` itself builds cleanly under `-Wall`. Generated modules
intentionally include `{-# OPTIONS_GHC -Wno-orphans -Wno-simplifiable-class-constraints #-}`.

In GHCi, evaluate `doubleM` on `5 :: Int` and QuickCheck its tick count:

```haskell
import qualified Memorist.Memorist as M
import qualified Test.QuickCheck as QC
let m = M.fromPure1 doubleM (5 :: Int)
(M.value (M.eval1 m), M.toInteger (M.infcost m M.fullDemand))
-- (10,1)
QC.quickCheck $ \(x :: Int) -> M.fromPure1 doubleM x `M.exactly` \_ _ -> (1 :: Int)
-- +++ OK, passed 100 tests.
```

`cost-translate` has no build-time dependency on `MemoristANT`: Cabal builds work
without `hs-pbt/`, and updating `hs-pbt/` requires rebuilding `MemoristANT:lib`
explicitly.

## Using `cost-translate`

### Command-Line Interface and Verification Gate

Run the translator through Stack so GHC's environment exposes `MemoristANT` and
`QuickCheck`:

```sh
stack exec -- cost-translate SOURCE.hs OUTPUT.hs
```

- **Arguments**: takes exactly two positional paths (`SOURCE.hs` and `OUTPUT.hs`) and
  accepts no flags; invalid invocations print `usage: cost-translate SOURCE.hs OUTPUT.hs`
  to stderr and exit nonzero.
- **Module naming and log**: names the generated module after `OUTPUT.hs`'s base name
  (which must be a valid uppercase Haskell module name, such as `MyQueueM.hs`) and writes
  a diagnostic and arity log to `OUTPUT.hs.log`.
- **Verification and atomic publication**: stages the candidate in a temporary directory
  and typechecks it with `ghc -fno-code` against `MemoristANT` and `QuickCheck` before
  atomically replacing `OUTPUT.hs`. Any failure leaves an existing `OUTPUT.hs` untouched
  and reports a categorized diagnostic (`source error`, source-located unsupported
  construct, invalid generated module name, `setup error`, or `generated-code type error`).
- **Library entry point**: `Cost.Translate` ([`src/Cost/Translate.hs`](src/Cost/Translate.hs))
  exposes `translateFile` and `generatedName` for programmatic use.

### Translating and Testing Your Own Module

Write a self-contained Haskell module importing only `Prelude`. If the module declares
`data` types and uses an explicit export list, export every datatype with all of its
constructors (for example, `Queue(..)`):

```sh
work=$(mktemp -d)
cat > "$work/MyQueue.hs" <<'EOF'
module MyQueue (Queue(..), enqueue, headQ) where

data Queue a = Queue [a] [a]

enqueue :: Queue a -> a -> Queue a
enqueue (Queue f r) x = Queue f (x : r)

headQ :: Queue a -> Maybe a
headQ (Queue [] _) = Nothing
headQ (Queue (x : _) _) = Just x
EOF

stack exec -- cost-translate "$work/MyQueue.hs" "$work/MyQueueM.hs"
stack exec -- ghci -ignore-dot-ghci -v0 -package MemoristANT -package QuickCheck \
    -i -i"$work" "$work/MyQueueM.hs"
```

When `SOURCE.hs` declares `data` types, generated code emits
`import qualified <SourceModule> as Source`, so pass `-i<sourceDir>` (and
`-i<outputDir>` if they differ) to `ghc` or `ghci`. In GHCi, lift pure values with
`M.fromPure1` and check costs with `M.infcost`, `M.upperboundby`, or `M.exactly`:

```haskell
import qualified Memorist.Memorist as M
import qualified Test.QuickCheck as QC
import qualified MyQueue as S
let q = S.Queue [1, 2 :: Int] [3]
M.toInteger (M.infcost (M.fromPure1 headQM q) M.fullDemand)
-- 1
QC.quickCheck $ \(f :: [Int]) (r :: [Int]) -> M.fromPure1 headQM (S.Queue f r) `M.exactly` \_ _ -> (1 :: Int)
-- +++ OK, passed 100 tests.
```

### Translation Model and Generated API

- **Entry ticks**: `cost-translate` instruments GHC's renamed syntax before
  optimization. Every positive-arity source function, generated record selector
  (`<field>M`), and `FoldableT` fold on `MaybeT`/`PairT` charges `1` entry tick (unlike
  the comparison-only ticks in the paper's manual Section 6.1 sorting examples).
  Constructors, zero-argument values, partial-application and composition adapters,
  conversions, and scalar operators emit `0` ticks while paying for any forced operands.
  Supported runtime list and stream combinators delegate to `hs-pbt/`.
- **Generated API and bounded demands**: source bindings gain an `M` suffix (`doubleM`);
  source `data` types and constructors gain `T` and `D` suffixes (`TreeT`, `TreeD`), with
  `Repr`, `Demand`, `LBoundDemand`, `DemandArb`, `ReprDemand`, and `ReprDemandArb`
  instances. Generated `gen<Type>Demand` and `shrink<Type>Demand` helpers bound demand
  depth by an integer budget so random demand generation terminates even on infinite
  structures.
- **Selective support**: generated modules emit `Scalar`, `FoldableT`, datatype-demand,
  and `Char` support only when their declarations need it. Runtime `Char` instances are
  emitted when local datatype fields or retained source uses require a `Char`
  representation; scalar `Char` comparisons and `Char`-valued type indices alone do not
  request them. A `Char`-free polymorphic module can accept caller-built `Char` thunks,
  though converting a client-only `Box Char` needs an explicit runtime `Char` instance
  provider. Outputs from distinct sources without `Char` representation dependencies can
  be imported together; two outputs that each require `Char` define conflicting orphan
  instances.

## Examples and Correspondence with the Paper

Checked-in source/translation pairs live in [`examples/`](examples). The table below
maps the paper's examples to their translated modules:

| Paper section | Source / Translation | Notes |
| :--- | :--- | :--- |
| Section 7 (and 3.2) | [`examples/ListPatternMatching.hs`](examples/ListPatternMatching.hs) / [`ListPatternMatchingM.hs`](examples/ListPatternMatchingM.hs) | Guard-first `take` matching the `takeM` output shown in Section 7, plus overlapping vs. disjoint equations |
| Sections 3.2–3.3, 5.3, 6.2 | [`examples/Lists.hs`](examples/Lists.hs) / [`ListsM.hs`](examples/ListsM.hs) | `take`, `repeat`, `replicate`, `append`, `concatRight` vs. `concatLeft`, fused vs. unfused `map`, `concatMap`, infinite streams |
| Section 6.1 | [`examples/InsertionSort.hs`](examples/InsertionSort.hs) / [`InsertionSortM.hs`](examples/InsertionSortM.hs) | Stable insertion sort under the entry-tick model (the paper's manual version ticks comparisons only) |
| Section 6.1 | [`examples/MergeSort.hs`](examples/MergeSort.hs) / [`MergeSortM.hs`](examples/MergeSortM.hs) | Bottom-up merge sort under the entry-tick model (the paper's manual version ticks comparisons only) |
| Section 6.3.1 | [`examples/BatchedLazy.hs`](examples/BatchedLazy.hs) / [`BatchedLazyM.hs`](examples/BatchedLazyM.hs) | Plain-datatype two-list lazy batched FIFO queue without user typeclasses or `SList` wrappers (`runTrace` and Section 6.3.2's banker's queue remain handwritten in `hs-pbt/`) |
| Additional case study | [`examples/NewtonRaphson.hs`](examples/NewtonRaphson.hs) / [`NewtonRaphsonM.hs`](examples/NewtonRaphsonM.hs) | Lazy Newton-Raphson square-root stream with absolute and relative stopping tests (not in Section 6 of the paper) |

[`examples/README.md`](examples/README.md) indexes the remaining core-language,
datatype, sharing, and translation-shape modules (`Basic`, `Guards`, `Datatypes`,
`Records`, `HigherKinded`, `Shared`, `ThunkArguments`, `ThunkMatching`,
`ScopedAnnotations`, `ConstructorEquations`, `TerminalDo`) and provides interactive GHCi
walkthroughs for `ListsM.hs`, `BasicM.hs`, `SharedM.hs`, and `BatchedLazyM.hs`. The
full reference and diagnostic fixture corpus lives in [`test/cases/`](test/cases).

## Testing and Validation

### Quick Example Verification

Verify that every checked-in `*M.hs` example matches a fresh translation and passes the
exact thunk-naming check in [`examples/checks/DatatypesSample.hs`](examples/checks/DatatypesSample.hs):

```sh
make -C examples check
```

Success produces an empty diff and exits with status `0`. After intentional translator
changes, regenerate checked-in examples with `make -C examples` and inspect the diff
(see [`examples/README.md`](examples/README.md#regenerating-and-checking-translations)).

### Full CI Validation Commands

Run the same three independent commands as GitHub Actions from the repository root:

```sh
sh scripts/validate.sh              # source policy, Cabal build, and runtime-free tests
sh scripts/validate.sh reference    # checked-in examples and the default reference suite
sh scripts/validate.sh integration  # both external-runtime integration suites
```

- **`sh scripts/validate.sh`** (CI timeout budget: 25 min): checks Fourmolu formatting
  and `src/` structural limits, ShellCheck, HLint, Python policy and wrapper self-tests,
  a warning-clean Cabal build (`-Wall -Werror`), and runtime-free CLI, diagnostic,
  selection, and fixture-policy tests. Requires only the
  [validation tools](docs/source-policy.md), without Stack or `hs-pbt/`.
- **`sh scripts/validate.sh reference`** (CI timeout budget: 40 min; faster on warm
  builds): verifies the pinned `hs-pbt/` commit, runs `make -C examples check`, and runs
  `cost-translate-test` across three parallel processes (passing reference value/cost
  differential tests against handwritten references, grammar-based QuickCheck property
  tests, and hygiene, builtin, local-value, failure, generated-function,
  generated-construction, and runtime-allocator checks). Prints `PASS` and the path to
  the full temporary log.
- **`sh scripts/validate.sh integration`** (CI timeout budget: 10 min): verifies the
  pinned `hs-pbt/` commit and runs both suites in [`integration/stack.yaml`](integration/stack.yaml):
  `cost-translate-integration` (handwritten feasibility probes P1–P7) and
  `runtime-higher-kinded` (external-runtime regressions). Prints `PASS` and the log path.

### Focused Runs and the Known-Failure Catalog

Build the CLI and runtime before invoking [`scripts/stack-test.sh`](scripts/stack-test.sh)
directly:

```sh
stack build cost-translate:exe:cost-translate MemoristANT:lib
sh scripts/stack-test.sh  # default passing reference cases, property tests, and infrastructure
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="double"
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="grammar-properties"
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="--list-reference-cases"
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="--known-failures"
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="--all-references"
sh scripts/stack-test.sh --stack-yaml integration/stack.yaml cost-translate-integration
```

The default reference run executes three processes in parallel and reports each worker's
elapsed time; explicit selectors run sequentially. Pass `<group>:<source>` to run a
single reference case.

The default `reference` suite excludes an explicit known-failure catalog in
[`test/ReferenceSelection.hs`](test/ReferenceSelection.hs). Its entries fall into two
documented groups:

1. **Top-level zero-argument value sharing**: reference tests expecting cached global
   values or dictionary-keyed top-level sharing, which `cost-translate` deliberately
   leaves as uncached `MemoristM` actions so exported functions need no environment
   record ([ADR 0004](docs/adr/0004-explicit-thunks-and-limited-function-translation.md)).
2. **Generated-code construction-guard checks**: static checks rejecting open
   `FoldableT` evidence in direct `foldr`/`foldl`/`concatMap` cases and nested
   `reprM` / demand-data `Eq`/`Show` observation checks in two datatype cases.

`--all-references` runs the entire inventory with unchanged assertions and exits nonzero
while any cataloged failure remains.

### Paper's Handwritten Runtime Case Studies (Optional)

To run the paper's original handwritten QuickCheck properties from Sections 3, 5, and 6
(including Okasaki's banker's queue), run `stack build && stack exec -- memorist` inside
[`hs-pbt/`](hs-pbt) (see [`hs-pbt/README.md`](hs-pbt/README.md)).

## Supported Subset and Limitations

### Supported Haskell Subset and Built-Ins

- **Module boundary**: one module per run, importing only `Prelude`.
- **Built-in runtime values and operators**: `head`, `tail`, `map`, `filter`, `zipWith`,
  `foldr`, `foldl`, `concatMap`, `Just`, `Nothing`, `True`, `False`, `otherwise`, unary
  negation (`-`), `(.)`, `error` (string-literal message), `undefined`, and scalar
  operators (`+`, `-`, `*`, `/`, `div`, `mod`, `quot`, `rem`, `==`, `/=`, `<`, `>`,
  `<=`, `>=`, `&&`, `||`). Define other `Prelude` functions (such as `(++)`, `take`,
  `reverse`, `abs`, and `not`) in the source module.
- **Built-in types and classes**: primitive scalars (`Int`, `Integer`, `Bool`, `Float`,
  `Double`, `Char`, `()`), containers (`[]`, `Maybe`, `(,)`), and standard classes
  (`Num`, `Eq`, `Ord`, `Fractional`, `Floating`, `Integral`, `Real`, `RealFrac`,
  `RealFloat`, `Enum`, `Bounded`, `Foldable`).
- **Supported constructs**: plain `data` declarations (recursive, non-regular,
  higher-kinded, record, infix), multi-equation functions, guards and pattern guards,
  `case`, `if`, `let`/`where`, named local functions with captures (including polymorphic
  and constrained positive-arity functions), monomorphic non-recursive local value
  bindings (including strict `let !x = ...`), top-level zero-argument value actions,
  named callbacks, prefix partial application, composition (`.`), pairs, and `()`.

### Cost-Model and Sharing Boundaries

- **Uniform entry ticks**: every positive-arity source function charges `1` entry tick;
  reproducing the comparison-only ticks in the paper's Section 6.1 sorting examples
  requires editing the generated module.
- **Monomorphic local value bindings**: zero-argument `let`/`where` value bindings are
  allowed when their inferred types introduce no fresh quantified type variables or local
  class constraints. Monomorphic locals may mention outer in-scope type variables and use
  an enclosing function's constraints (such as `let y = keep x` inside
  `foo :: a -> (a, a)`) while sharing one `M.lazy` thunk. Repeated references to the same
  local binder reuse its thunk, a separate local alias binding allocates its own thunk,
  and strict local bindings (`let !x = ...`) force to weak head normal form before
  continuing. Locally polymorphic or constrained zero-argument value bindings are
  rejected with a source-located diagnostic before pruning—even when unused, in a dead
  branch, or left unannotated and used at one concrete type (for example, an unannotated
  `let xs = []` or `let unused = error "msg"` that GHC generalizes). Named positive-arity
  local functions and top-level zero-argument values may still be polymorphic or
  constrained.
- **Uncached top-level values**: top-level zero-argument values (`seedM :: M.MemoristM Int`,
  as well as generalized actions such as
  `sharedM :: (Eq a, Scalar a, Num a) => M.MemoristM a`) remain uncached `MemoristM`
  actions so top-level functions stay directly callable without an environment record
  ([`examples/Shared.hs`](examples/Shared.hs)).
- **No tying the knot**: recursive zero-argument value bindings (such as
  `repeat x = xs where xs = x : xs`) are rejected, matching Section 7 ("Tying the knot")
  of the paper.

### Comparisons, Errors, and `Char` Instances

- **Scalar comparisons and strict operators**: arithmetic and comparison operators force
  both operands, whereas `&&` and `||` short-circuit. `cost-translate` restricts
  `Eq`/`Ord` comparisons to primitive scalars (`Int`, `Integer`, `Bool`, `Float`,
  `Double`, `Char`, `()`) or `Scalar`-constrained type variables so comparisons never
  observe thunk metadata.
- **Errors**: `error "message"` and `undefined` are supported. Error messages must be
  string literals (parentheses and type annotations are allowed); computed `[Char]`
  messages are rejected with a source-located diagnostic. Unused arguments, fields, and
  branches stay lazy.
- **`Char` orphan instances**: two generated modules that each require runtime `Char`
  instances define conflicting orphan instances and cannot be imported together.

### Unsupported Constructs

- **Expressions**: anonymous lambdas, operator sections, `$`, record updates, list
  comprehensions and arithmetic ranges, tuples beyond pairs, unsaturated non-nullary
  constructors, and computed `error` messages.
- **Declarations and types**: imports other than `Prelude`, `deriving`, `newtype`, type
  synonyms, user typeclasses and instances, strict data fields, and existential,
  constrained, or indexed GADTs.
- **Bindings and patterns**: destructuring pattern bindings, irrefutable (`~`) patterns,
  locally polymorphic or constrained zero-argument value bindings, recursive
  zero-argument value bindings, and point-free function aliases without static arity.
- **Language extensions**: `Strict`, `StrictData`, and `RebindableSyntax`.

## Codebase Guide

- `app/` — CLI entry point (`app/Main.hs`).
- `src/Cost/Translate.hs` — Public library entry point (`Cost.Translate`), which
  coordinates code generation, diagnostics, GHC verification, and atomic publication of
  the generated module.
- `src/Cost/Translate/` — Internal translator modules:
  - `Frontend.hs` — Runs the GHC API session (`noBackend`), checks the source,
    and renders the translated module.
  - `Frontend/` — Lowers expressions and patterns from GHC’s renamed syntax.
    `Frontend/NameAllocation.hs` assigns fresh identifiers, `Frontend/LocalBindings.hs`
    handles local functions and shared values, and
    `Frontend/Expression/CallsAndConstructors.hs` emits function calls and
    constructor applications.
  - `Builtins.hs` — Compiler-identity registry for supported types, classes, and values.
  - `TypeEvidence.hs` — Recovers instantiated types for selected source expressions.
  - `ScalarTypes.hs` — Checks comparisons in GHC Core and generates the `Scalar`
    class and its instances.
  - `Datatypes/`, `Kinds/` — `*T`/`*D` types, conversions, and higher-kinded lifting.
    `Datatypes/DemandGeneration.hs` builds budget-bounded demand generators and
    compatible shrinkers.
  - `Callable.hs`, `Primitive.hs`, `Foldable.hs` — Calling-convention adapters,
    scalar operators, and `FoldableT`.
  - `Output/`, `Pretty.hs` — Direct GHC `GhcPs` AST construction and single-pass
    pretty-printing.
- `examples/` — Pure Haskell sources paired with checked-in `*M.hs` translations
  ([examples guide](examples/README.md)).
- `hs-pbt/` — Pinned external `MemoristANT` runtime submodule
  ([runtime contract](docs/runtime.md)).
- `test/` — Reference value/cost test suite (`test/cases/`), grammar-based property
  tests, static fixture-policy checks
  ([reference-policy specimens](test/reference-policy/README.md)), runtime-allocator
  checks, and Python policy tests.
- `integration/` — Separate Stack project with external-runtime feasibility probes and
  runtime behavior suites.
- `scripts/` and `docs/` — Shared validation/test scripts, domain glossary
  ([`CONTEXT.md`](CONTEXT.md)), architecture decision records
  ([`docs/adr/`](docs/adr)), [runtime contract](docs/runtime.md), and
  [source-check policy](docs/source-policy.md).

## License

Licensed under the [MIT License](LICENSE); `hs-pbt/` remains under its own license.

## AI Usage Declaration

This project uses generative AI tools under human direction and review.
