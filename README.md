# Haskell Cost-Monadic Translator

`cost-translate` translates a single pure Haskell module into an instrumented module for
`MemoristANT`, so you can measure the work needed to observe all or part of a lazy result.
Translated code represents datatype fields and local values as explicit thunks (`Th`) in
`MemoristM`, counts source function entries as ticks alongside output values, and generates
conversions and demand generators for testing in GHCi or QuickCheck.

## Setup and First Example

Requires GHC 9.10.3 and Stack. `stack.yaml` pins LTS 24.22 and `QuickCheck-2.17.1.0` and
registers both packages; Git pins the [external `hs-pbt/` submodule](hs-pbt) tracking
[upstream `MemoristANT`](https://github.com/hzelkatz/memorist-hs-pbt/tree/main) (see
[runtime setup](docs/runtime.md#setup-and-build)). From the repository root, initialize the
runtime, build both packages, translate [the `Basic` example](examples/Basic.hs)
(`double x = x + x`), and load the output in GHCi:

```sh
git submodule sync -- hs-pbt
git submodule update --init -- hs-pbt
stack build MemoristANT:lib cost-translate

work=$(mktemp -d)
stack run cost-translate -- examples/Basic.hs "$work/Generated.hs"
stack exec -- ghci -ignore-dot-ghci -v0 -package MemoristANT -package QuickCheck \
    -i -i"$work" "$work/Generated.hs"
```

In GHCi, evaluate `doubleM` on `5 :: Int`:

```haskell
import qualified Memorist.Memorist as M
let m = M.fromPure1 doubleM (5 :: Int)
(M.value (M.eval1 m), M.toInteger (M.infcost m M.fullDemand))
```

GHCi prints `(10,1)`: `doubleM` runs `M.tick` (`1` tick), `M.fromPure1` wraps `5` in a
zero-cost thunk, and `+` charges `0` entry ticks while reusing the forced `x`.

`cost-translate` has no build-time dependency on `MemoristANT`: Cabal builds work without
`hs-pbt/`, and updating `hs-pbt/` requires rebuilding `MemoristANT:lib`. See the
[examples guide](examples/README.md) for GHCi walkthroughs and an index of checked-in `*M.hs`
modules.

## Cost, Demand, and Sharing

- **Entry ticks**: `cost-translate` instruments GHC's renamed syntax before optimization
  ([source cost semantics](docs/adr/0001-source-cost-semantics.md)). Translated functions,
  generated record selectors (`<field>M`), and emitted `FoldableT` folds on `MaybeT`/`PairT`
  charge `1` entry tick (`ListT` delegates to `Memorist.Example.List`); constructors,
  adapters, conversions, and scalar operators add `0` entry ticks while still paying for any
  thunks they force.
- **Full vs. partial demand**: A *demand* specifies how much of a lazy result you inspect,
  marking each thunk field (`M.Th a`) as `M.Skip` (asks nothing of that field) or `M.Need d`
  (forces it and applies sub-demand `d`). Use `M.infcost m M.fullDemand` for a whole finite
  value, or `M.infcost' m d` with a concrete partial demand—even on infinite structures.
- **Sharing and generated API**: Translated functions (`doubleM :: M.Th Int -> M.MemoristM Int`)
  and top-level values (`seedM :: M.MemoristM Int`) are plain module-level bindings with no
  initializer or environment record. Local `let`/`where` bindings, arguments, and constructor
  fields are represented as thunks shared across their uses (supported polymorphic locals
  share natively), whereas top-level values are uncached monadic actions: each execution
  recomputes without reusing results or thunks from a previous execution ([thunk design](docs/adr/0004-explicit-thunks-and-limited-function-translation.md);
  [sharing example](examples/Shared.hs)). For each source `data` type such as `Tree a`, the
  generated module exports `TreeT`, `TreeD`, `Repr`/`Demand` instances, and QuickCheck
  helpers (`genTreeDemand`, `shrinkTreeDemand`).

## Translating Modules and Practical Limits

Run `stack run cost-translate -- SOURCE.hs OUTPUT.hs` using an uppercase Haskell module name
as the output base name (for example, `Generated.hs` emits `module Generated where`). Each
run logs to `OUTPUT.hs.log` and typechecks a staged candidate with `ghc -fno-code` against
`MemoristANT` and `QuickCheck` before atomically publishing `OUTPUT.hs` ([external runtime interface](docs/adr/0003-external-monadic-interface.md)).
On failure, it exits non-zero, preserves any existing `OUTPUT.hs`, and logs the diagnostic
(plus any rejected candidate, if one was generated) in `OUTPUT.hs.log`; if GHC cannot find
runtime modules, initialize `hs-pbt/` and run `stack build MemoristANT:lib`.

Generated modules emit `import qualified <SourceModule> as Source` only when the source
defines `data` types needing `Repr` conversions (modules like `Basic.hs` omit it). When your
source declares datatypes, pass `-i<sourceDir>` to GHC/GHCi and export every datatype and
its constructors (such as `Tree(..)`) if you use an explicit export list.

- **Scope**: One module per run ([single-module boundary](docs/adr/0002-ghc-api-and-single-module-boundary.md)),
  importing only `Prelude` (or `repeatly` from `Memorist.Example.NewtonRaphson`), with plain
  `data` types (no `deriving`), multi-equation functions, `case`, guards, local functions,
  non-recursive value bindings (including unconstrained `let !x = ...`), and standard
  list/fold combinators. Unsupported forms include lambdas, sections, `newtype`/type
  synonyms/GADTs, user typeclasses, strict fields, irrefutable patterns, recursive value
  bindings, point-free aliases without static arity (write `f xs = map g xs`), record
  updates, list comprehensions, and tuples beyond `(a, b)` and `()`.
- **Strict operators and scalar comparisons**: Translated arithmetic operators demand their
  operands, and translated comparisons demand both operands. Comparisons are further
  restricted to primitive scalars (`Int`, `Integer`, `Bool`, `Float`, `Double`, `Char`, `()`)
  or `Scalar`-marked type variables, because runtime `Eq`/`Ord` on thunked types compares
  thunk metadata. If a custom instance ignores an operand, the translated call still forces
  it and may charge extra ticks or diverge; caller-supplied instances for those translated
  operators must also respect thunk accounting (never reading `tval` or bypassing `force`).
- **Typechecking vs. construction checks**: `cost-translate` checks only that generated code
  typechecks against `MemoristANT` and `QuickCheck`; some typechecking outputs (such as
  legacy polymorphic sharing fallbacks or open `FoldableT` calls) stay outside the stricter
  construction-only contract enforced by the reference suite.

## Testing and Validation

- **Runtime-free checks**: `sh scripts/validate.sh` runs formatting, source limits, lint,
  policy checks, a warning-clean Cabal build, and runtime-free tests without `hs-pbt/`. See
  the [source-check guide](docs/source-policy.md) for tool pins, standalone lint, and
  integration suites.
- **Reference and construction suite**: Run via `sh scripts/stack-test.sh` (groups in the
  [test suite registry](test/Main.hs)). Beyond CLI typechecking, it verifies runtime modules
  against [audited source fingerprints](test/ConstructionRuntime.hs), enforces
  construction-only rules, and compares values and ticks against handwritten references.
  Because the pinned `hs-pbt/` submodule's `Memorist.Base.Thunk` differs from its audited
  fingerprint, reference cases and construction checks stop at setup against this pin; CLI
  typechecking and runtime-free checks (`validate.sh`, `diagnostics`, `fixture-policy`,
  `--list-reference-cases`) do not depend on that check.

```sh
sh scripts/stack-test.sh  # passing references + infrastructure
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="--known-failures"
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="--list-reference-cases"
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="anf-scoped-renaming:test/cases/anf-scoped-renaming/Renamed.hs"
```

`scripts/stack-test.sh` writes full output to a temporary log and prints its path even on
success; open that log to read the `--list-reference-cases` inventory. Use `--all-references`
to include passing cases and the [known-failure catalog](test/ReferenceSelection.hs), or pass
a group (such as `double`) or `<group>:<source>` selector.

## License

Licensed under the [MIT License](LICENSE). The external `hs-pbt/` submodule remains subject
to its own license.

## AI Usage Declaration

This project uses generative AI tools under human direction and review.
