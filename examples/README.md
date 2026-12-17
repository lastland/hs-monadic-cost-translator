# Examples

Each pure source module in this directory sits beside its checked-in `*M.hs`
translation (such as [`Basic.hs`](Basic.hs) and [`BasicM.hs`](BasicM.hs)).
`Lists`, `InsertionSort`, `MergeSort`, and `BatchedLazy` translate case studies
from Sections 3, 5, and 6 of *QuickChecking the Cost of Laziness over Infinite
Structures* under `cost-translate`'s entry-tick model, `ListPatternMatching`
includes the guard-first `take` whose translation (`takeM`) appears in Section 7,
and `NewtonRaphson` adds a lazy infinite-stream square-root case study. Under
the entry-tick model, each translated function entry or record selector charges
**1 tick**, while constructors, adapters, and scalar operators charge **0**—unlike
the comparison-only ticks in the paper's manual Section 6.1 sorting examples.
`BatchedLazy` adapts Section 6.3.1's batched queue to a plain `data` type
without user typeclasses; the paper's `runTrace` harness and Section 6.3.2's
banker's queue remain handwritten in [`hs-pbt/`](../hs-pbt). See the
[root README](../README.md) for setup and the full cost model.

## Module Index

### Paper and Stream Case Studies

| Source / Translation | Focus |
| :--- | :--- |
| [`Lists.hs`](Lists.hs) / [`ListsM.hs`](ListsM.hs) | `repeat`, `take`, `replicate`, `append`, `concatRight` vs. `concatLeft`, fused vs. unfused `map`/`concatMap`, infinite streams (Sections 3.2–3.3, 5.3, 6.2) |
| [`InsertionSort.hs`](InsertionSort.hs) / [`InsertionSortM.hs`](InsertionSortM.hs) | Stable insertion sort reusing the untouched sorted suffix (Section 6.1, entry-ticked) |
| [`MergeSort.hs`](MergeSort.hs) / [`MergeSortM.hs`](MergeSortM.hs) | Bottom-up merge sort with pairwise run merging (Section 6.1, entry-ticked) |
| [`BatchedLazy.hs`](BatchedLazy.hs) / [`BatchedLazyM.hs`](BatchedLazyM.hs) | Plain-datatype two-list lazy FIFO queue suspending rear-list reversal in `dequeueM` (Section 6.3.1 adaptation, entry-ticked) |
| [`NewtonRaphson.hs`](NewtonRaphson.hs) / [`NewtonRaphsonM.hs`](NewtonRaphsonM.hs) | Additional lazy square-root stream with absolute and relative stopping tests (not in Section 6 of the paper) |

### Core Language, Datatypes, and Sharing

| Source / Translation | Focus |
| :--- | :--- |
| [`Basic.hs`](Basic.hs) / [`BasicM.hs`](BasicM.hs) | Entry ticks, monomorphic local `let` sharing, captured locals, unused bottoms |
| [`Guards.hs`](Guards.hs) / [`GuardsM.hs`](GuardsM.hs) | Ordered equations, pattern guards, literal patterns, short-circuit booleans |
| [`ListPatternMatching.hs`](ListPatternMatching.hs) / [`ListPatternMatchingM.hs`](ListPatternMatchingM.hs) | Overlapping vs. disjoint equations and guard-first `take` (Section 3.2 and Section 7 `takeM` listing) |
| [`Datatypes.hs`](Datatypes.hs) / [`DatatypesM.hs`](DatatypesM.hs) | Recursive `Tree`, non-regular `Nested`, infinite `grow`, generated demand helpers |
| [`Records.hs`](Records.hs) / [`RecordsM.hs`](RecordsM.hs) | Record selectors, infix `:*:`, nested `Maybe` and pair fields |
| [`HigherKinded.hs`](HigherKinded.hs) / [`HigherKindedM.hs`](HigherKindedM.hs) | Higher-kinded fields (`Higher`, `Fix`, `Nest`, `Mixed`) and infinite structures |
| [`Shared.hs`](Shared.hs) / [`SharedM.hs`](SharedM.hs) | Uncached top-level monadic values (`seedM`, polymorphic `sharedM`) |

### Focused Translation-Shape Examples

These five pairs highlight specific translation rules and back reference test
selectors (see [Testing and Validation](../README.md#testing-and-validation)):

| Source / Translation | Selector | Focus |
| :--- | :--- | :--- |
| [`ThunkArguments.hs`](ThunkArguments.hs) / [`ThunkArgumentsM.hs`](ThunkArgumentsM.hs) | `manual-thunk-arguments` | Passing existing thunks directly vs. suspending computed arguments in `M.lazy` |
| [`ThunkMatching.hs`](ThunkMatching.hs) / [`ThunkMatchingM.hs`](ThunkMatchingM.hs) | `manual-thunk-matching` | Preserving thunk identity across `case`/pattern guards, monomorphic locals, and top-level `shared`/`sharedEmpty` actions |
| [`ScopedAnnotations.hs`](ScopedAnnotations.hs) / [`ScopedAnnotationsM.hs`](ScopedAnnotationsM.hs) | `manual-scoped-annotations` | Keeping outer type annotations accurate across parameters and top-level `shared` actions under shadowing inner `forall` scopes |
| [`ConstructorEquations.hs`](ConstructorEquations.hs) / [`ConstructorEquationsM.hs`](ConstructorEquationsM.hs) | `manual-constructor-equations` | Merging constructor inspections while respecting wildcard and variable guards |
| [`TerminalDo.hs`](TerminalDo.hs) / [`TerminalDoM.hs`](TerminalDoM.hs) | `manual-terminal-do` | Flat conditional `do` blocks vs. scoped annotations and branch-local `let` |

## Trying Examples in GHCi

With `MemoristANT` built, start GHCi from the repository root:

```sh
stack exec -- ghci -ignore-dot-ghci -package MemoristANT -package QuickCheck -i -iexamples examples/ListsM.hs
```

Pass `-i -iexamples` so GHCi resolves `Source` imports. Outputs from distinct
sources can coexist when they do not require runtime `Char` instances. Two
outputs that both provide those instances still conflict. The snippets use
`:load`, which clears `let` bindings, so each includes its own setup.

### QuickChecking translated paper examples (`ListsM.hs`)

With [`ListsM.hs`](ListsM.hs) loaded, run translated versions of the paper's
list bounds against `M.upperboundby`:

```haskell
import qualified Memorist.Memorist as M
import qualified Memorist.Data.List as L
import qualified Test.QuickCheck as QC

-- Section 3.3: replicate over an infinite repeat stream
QC.quickCheck $ \(n :: Int) (x :: Int) -> M.fromPure2 replicateM n x `M.upperboundby` \_ _ -> 2 * max 1 (n + 1)
-- +++ OK, passed 100 tests.

-- Section 5.3: demand-proportional cost of append
QC.quickCheck $ \(xs :: [Int]) (ys :: [Int]) -> M.fromPure2 appendM xs ys `M.upperboundby` \_ d -> L.sizeD 1 d
-- +++ OK, passed 100 tests.

-- Section 6.2: foldr-based concat passes; foldl-based concat fails
QC.quickCheck $ \(xss :: [[Int]]) -> M.fromPure1 concatRightM xss `M.upperboundby` \_ d -> 2 * (L.sizeD 1 d + length xss) + 1
-- +++ OK, passed 100 tests.

QC.quickCheck $ \(xss :: [[Int]]) -> M.fromPure1 concatLeftM xss `M.upperboundby` \_ d -> 2 * (L.sizeD 1 d + length xss) + 1
-- Fails with a small counterexample such as [[0,0],[],[],[]]
-- ConsD (Need 0) (Need (ConsD (Need 0) (Need NilD)))
-- Computed cost: 16; Expected: 15
```

### Local sharing vs. top-level values (`BasicM.hs` and `SharedM.hs`)

In [`Basic.hs`](Basic.hs), `double x = x + x` and
`shared x = let y = double x in y + y`:

```haskell
:load examples/BasicM.hs
import qualified Memorist.Memorist as M
let run :: M.Demand a => M.MemoristM a -> (a, Integer); run m = (M.value (M.eval1 m), M.toInteger (M.infcost m M.fullDemand))
run (M.fromPure1 doubleM (5 :: Int))
-- (10,1)
run (M.fromPure1 sharedM (5 :: Int))
-- (20,2)
```

`sharedM` evaluates `doubleM x` once and reuses its thunk across `y + y` (2
ticks instead of 3). Monomorphic local value sharing also covers `let`/`where`
bindings whose types mention outer in-scope type variables or outer
constraints, such as `local x = let shared = keep x in pair shared shared` in
[`ThunkArguments.hs`](ThunkArguments.hs) and `local x = let bound = work x in
case bound of y -> (bound, y)` (`Num a => a -> (a, a)`) in
[`ThunkMatching.hs`](ThunkMatching.hs). Repeated references to the same local
binder reuse one `M.lazy` thunk, whereas a separate local alias binding
allocates its own thunk, and locally polymorphic or constrained zero-argument
local value bindings are rejected at translation time.

In [`Shared.hs`](Shared.hs), `seed = double 5`, `first x = seed + x`, and
`second x = seed + x`:

```haskell
:load examples/SharedM.hs
import qualified Memorist.Memorist as M
let run :: M.Demand a => M.MemoristM a -> (a, Integer); run m = (M.value (M.eval1 m), M.toInteger (M.infcost m M.fullDemand))
run (do a <- M.fromPure1 firstM (5 :: Int); b <- M.fromPure1 secondM (5 :: Int); pure (a + b))
-- (30,4)
```

Because top-level `seedM :: M.MemoristM Int` is an uncached action, calling
`firstM` and `secondM` evaluates `seedM` twice for 4 ticks instead of 3.
Top-level polymorphic and constrained zero-argument values—such as `shared` in
[`Shared.hs`](Shared.hs) and [`ScopedAnnotations.hs`](ScopedAnnotations.hs),
and `shared` and `sharedEmpty` in [`ThunkMatching.hs`](ThunkMatching.hs)—stay
valid under the same uncached action model.

### Generated datatypes and partial demand (`BatchedLazyM.hs`)

In [`BatchedLazyM.hs`](BatchedLazyM.hs), `dequeueM` suspends `checkM` in the
second field of the returned pair:

```haskell
:load examples/BatchedLazyM.hs
import qualified Memorist.Memorist as M
import qualified BatchedLazy as Q
let q = foldl Q.enqueue Q.empty [1, 2, 3 :: Int]
let dq = M.fromPure1 dequeueM q
let elemOnly = M.JustD (M.Need (M.PairD (M.Need (1 :: Int)) M.Skip))
M.toInteger (M.infcost' dq elemOnly)
-- 1
M.toInteger (M.infcost dq M.fullDemand)
-- 6
```

Auto-generated `Repr` and `Demand` instances for `Batched` let `M.fromPure1`
lift `q` directly; skipping the tail queue charges 1 tick (`dequeueM`), whereas
`M.fullDemand` forces `checkM`, `reverseRearM`, and three `rev` calls for 6
ticks.

## Regenerating and Checking Translations

From the repository root, choose whether to update the translations or check them:

```sh
make -C examples        # regenerate *M.hs files in place
make -C examples check  # compare fresh translations with the working tree
```

Both commands build `cost-translate` and `MemoristANT:lib`, translate each
source through the CLI, and run
[`checks/DatatypesSample.hs`](checks/DatatypesSample.hs) to verify the exact
thunk-naming layout of `DatatypesM.sampleM`. Git ignores companion `*M.hs.log`
files.

`check` regenerates in a temporary directory and shows a diff for stale,
missing, or obsolete translations. `sh scripts/validate.sh reference` runs
this check before the reference suite.
