# Haskell Cost-Monadic Translator

`cost-translate` is the prototype automated translator described in Section 7 ("Automating the
translation") of *QuickChecking the Cost of Laziness over Infinite Structures*. From a single
pure Haskell module, it generates a `MemoristANT` module containing translated functions,
representation (`*T`) and demand (`*D`) datatypes, `Repr`/`Demand`/`DemandArb` instances, and
budget-bounded QuickCheck demand generators and shrinkers.

## Setup and Quick Start

Requires GHC 9.10.3 and Stack. `stack.yaml` pins LTS 24.22 and `QuickCheck-2.17.1.0`; Git pins
[`hs-pbt/`](hs-pbt) to [`MemoristANT` at `7ef48856`](https://github.com/hzelkatz/memorist-hs-pbt/tree/7ef48856777ad0165b3bcdcfb0a49c22288390e5).
From the repository root, initialize the runtime, build both packages, translate
[`examples/Basic.hs`](examples/Basic.hs) (`double x = x + x`), and open the output in GHCi:

```sh
git submodule sync -- hs-pbt
git submodule update --init -- hs-pbt
stack build MemoristANT:lib cost-translate

work=$(mktemp -d)
stack run cost-translate -- examples/Basic.hs "$work/Generated.hs"
stack exec -- ghci -ignore-dot-ghci -v0 -package MemoristANT -package QuickCheck \
    -i -i"$work" "$work/Generated.hs"
```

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

`cost-translate` has no build-time dependency on `MemoristANT`: Cabal builds work without
`hs-pbt/`, and updating `hs-pbt/` requires rebuilding `MemoristANT:lib`. See
[`examples/README.md`](examples/README.md) for GHCi walkthroughs and checked-in `*M.hs` modules.

## Translation Model

- **Entry ticks**: `cost-translate` instruments GHC's renamed syntax before optimization. Every
  positive-arity source function, generated record selector (`<field>M`), and `FoldableT` fold
  on `MaybeT`/`PairT` charges `1` entry tick (unlike the paper's manual sorting examples, which
  tick only comparisons). Constructors, zero-argument values, partial-application/composition
  adapters, conversions, and scalar operators emit `0` ticks while paying for any forced
  operands. Supported runtime list/stream combinators delegate to `hs-pbt/`.
- **Generated API and bounded demands**: Source bindings gain an `M` suffix (`doubleM`); source
  `data` types and constructors gain `T` and `D` suffixes (`TreeT`, `TreeD`), with `Repr`,
  `Demand`, `LBoundDemand`, `DemandArb`, `ReprDemand`, and `ReprDemandArb` instances. Generated
  `gen<Type>Demand` and `shrink<Type>Demand` helpers bound demand depth by an integer budget so
  random demand generation terminates even on infinite structures.
- **Selected support**: Generated modules include Scalar, Foldable, and datatype-demand
  support only when their declarations need it. Runtime `Char` instances are emitted when
  local datatype fields or retained source uses require a Char representation; scalar Char
  comparisons and Char-valued type indices alone do not request those instances.
  A Char-free polymorphic module can accept caller-built Char thunks, but converting a
  later client-only `Box Char` needs an explicit runtime Char instance provider. Outputs
  from distinct sources without Char representation dependencies can be imported together
  with such a provider.
  Two outputs that each require Char still define conflicting runtime orphan instances.
- **Sharing boundary**: Monomorphic non-recursive local `let`/`where` value bindings, arguments,
  and constructor fields share thunks across uses. Repeated references to the same local value
  binder reuse its `M.lazy` thunk, whereas a separate local alias binding allocates its own thunk,
  and strict local bindings (`let !x = ...`) force to weak head normal form before continuing.
  Top-level zero-argument values (`seedM :: M.MemoristM Int`, as well as generalized actions such
  as `sharedM :: (Eq a, Scalar a, Num a) => M.MemoristM a`) remain uncached `MemoristM` actions so
  top-level functions stay directly callable without an environment record
  ([`examples/Shared.hs`](examples/Shared.hs)).
- **Verification gate**: `stack run cost-translate -- SOURCE.hs OUTPUT.hs` names the generated
  module after `OUTPUT`'s base name (must be an uppercase Haskell module name), logs to
  `OUTPUT.hs.log`, and typechecks a staged candidate with `ghc -fno-code` against `MemoristANT`
  and `QuickCheck` before atomically replacing `OUTPUT.hs`. Failures leave any existing
  `OUTPUT.hs` untouched. When `SOURCE.hs` declares `data` types, generated code emits
  `import qualified <SourceModule> as Source`, so pass `-i<sourceDir>` to GHC/GHCi and export
  each datatype with its constructors (such as `Tree(..)`) when using an explicit export list.

## Supported Subset and Limits

- **Imports and library bindings**: `cost-translate` accepts one module per run, importing only
  `Prelude`. Built-in runtime replacements cover `head`, `tail`, `map`, `filter`, `zipWith`,
  `foldr`, `foldl`, `concatMap`, `Just`, `Nothing`, and scalar operators (`+`, `-`, `*`, `/`,
  `div`, `mod`, `quot`, `rem`, `==`, `/=`, `<`, `>`, `<=`, `>=`, `&&`, `||`). Define other
  `Prelude` functions (such as `(++)`, `take`, `reverse`, `abs`, and `not`) in the source module.
- **Supported constructs**: Plain `data` types (recursive, non-regular, higher-kinded, record,
  infix), multi-equation functions, guards and pattern guards, `case`, `if`, `let`/`where`,
  named local functions with captures (including polymorphic and constrained positive-arity
  functions), monomorphic non-recursive local value bindings (including `let !x = ...`),
  top-level zero-argument value actions, named callbacks, prefix partial application,
  composition (`.`), pairs, and `()`.
- **Local value bindings**: Zero-argument `let`/`where` value bindings are allowed when their
  inferred types introduce no fresh quantified type variables or local class constraints.
  Monomorphic locals may refer to outer in-scope type variables and use an enclosing function's
  constraints (such as `let y = keep x` inside `foo :: a -> (a, a)`) while sharing one thunk.
  Locally polymorphic or constrained zero-argument value bindings are rejected with a
  source-located diagnostic before pruning—even when unused, in a dead branch, or left
  unannotated and used at one concrete type (for example, an unannotated `let xs = []` or
  `let unused = error "msg"` that GHC generalizes). Named positive-arity local functions and
  top-level zero-argument values may still be polymorphic or constrained.
- **Scalar comparisons and strict operators**: Arithmetic and comparison operators force both
  operands, whereas `&&` and `||` short-circuit. `cost-translate` restricts `Eq`/`Ord`
  comparisons to primitive scalars (`Int`, `Integer`, `Bool`, `Float`, `Double`, `Char`, `()`) or
  `Scalar`-constrained type variables so comparisons never observe thunk metadata.
- **Failures**: `error "message"` and `undefined` are supported. Error messages must be string
  literals; parentheses and type annotations are allowed. Computed `[Char]` messages are
  rejected with a source-located diagnostic. Unused arguments, fields, and branches stay lazy.
- **Unsupported**: Lambdas, operator sections, `$`, `deriving`, `newtype`, type synonyms, user
  typeclasses/instances, strict fields, existential/constrained/indexed GADTs, destructuring
  pattern bindings, irrefutable patterns, locally polymorphic or constrained zero-argument value
  bindings, recursive zero-argument value bindings (tying the knot), point-free function aliases
  without static arity, unsaturated non-nullary constructors, record updates, list
  comprehensions/ranges, tuples beyond pairs, and `Strict`/`StrictData`/`RebindableSyntax`.

## Codebase Guide

- `app/` — CLI entry point (`app/Main.hs`).
- `public/` — Public library facade (`Cost.Translate`).
- `src/Cost/` — Verification and atomic publication (`Publication.hs`), plus the
  translator pipeline in `src/Cost/Translate/`:
  - `Frontend.hs`, `Frontend/` — GHC API session (`noBackend`), semantic gates, name resolution,
    monomorphic local-value lowering (`Frontend/LocalValues.hs`), and expression/pattern lowering
    from renamed syntax.
  - `Builtins.hs` — Compiler-identity registry for supported types, classes, and values.
  - `Datatypes/`, `Kinds/` — `*T`/`*D` types, conversions, higher-kinded lifting,
    and budget-bounded demand generators.
  - `Validation.hs`, `Callable.hs`, `Primitive.hs`, `Foldable.hs` — Core scalar-comparison
    checks, calling-convention adapters, scalar operators, and `FoldableT`.
  - `Output/`, `Pretty.hs` — Direct GHC `GhcPs` AST construction and single-pass pretty-printing.
- `examples/` — Pure Haskell sources paired with checked-in `*M.hs` translations
  ([examples guide](examples/README.md)).
- `hs-pbt/` — Pinned external `MemoristANT` runtime submodule ([runtime contract](docs/runtime.md)).
- `test/` — Reference value/cost test suite (`test/cases/`), grammar-based property tests,
  static fixture-policy checks ([reference-policy specimens](test/reference-policy/README.md)),
  runtime-allocator checks, and Python policy tests.
- `integration/` — Separate Stack project with external-runtime feasibility probes and runtime
  behavior suites.
- `scripts/` and `docs/` — Validation/test scripts, [source-check policy](docs/source-policy.md),
  [runtime contract](docs/runtime.md), and ADRs (`docs/adr/`).

## Testing and Validation

Run the same three checks as CI from the repository root:

```sh
sh scripts/validate.sh              # source checks, Cabal build, and runtime-free tests
sh scripts/validate.sh reference    # checked-in examples and the default reference suite
sh scripts/validate.sh integration  # both integration suites
```

Each command runs independently. The first needs only the [validation tools](docs/source-policy.md).
The other two require Stack and the [pinned `hs-pbt/` submodule](docs/runtime.md).
If an example translation is out of date, [regenerate it](examples/README.md#regenerating-and-checking-translations)
with `make -C examples` and review the diff.

For focused runs or the full known-failure inventory, build the CLI and runtime first:

```sh
stack build cost-translate:exe:cost-translate MemoristANT:lib
sh scripts/stack-test.sh  # passing reference cases, property tests, and infrastructure
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="double"
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="grammar-properties"
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="--all-references"
sh scripts/stack-test.sh --stack-yaml integration/stack.yaml cost-translate-integration
```

The default reference suite runs three test processes in parallel on one machine.
With explicit test arguments, the runner executes the selected tests sequentially.
`scripts/stack-test.sh` prints the path to a temporary log with the full output
and, for default runs, each process's elapsed time.

Pass `--known-failures`, `--list-reference-cases`, or `<group>:<source>` to filter or inspect cases
([known-failure catalog](test/ReferenceSelection.hs)). If setup reports a runtime fingerprint
mismatch, verify `hs-pbt/` matches the pinned revision and rebuild `MemoristANT:lib`
([runtime contract](docs/runtime.md)).

## License

Licensed under the [MIT License](LICENSE); `hs-pbt/` remains under its own license.

## AI Usage Declaration

This project uses generative AI tools under human direction and review.
