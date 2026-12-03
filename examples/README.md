# Examples

Each pure Haskell module here sits beside its checked-in `*M.hs`
translation (such as [`Basic.hs`](Basic.hs) and [`BasicM.hs`](BasicM.hs)).
Read a pair side by side, or load a `*M.hs` file in GHCi directly. See
the [root README](../README.md) for setup and the full cost model. For
the counts below, every translated call (and record selector) adds
**1 tick** on entry; constructors, `M.lazy`, and scalar operators add **0**.

## Choosing an Example

### Core and Data-Structure Modules

| Source / Translation | Focus |
| :--- | :--- |
| [`Basic.hs`](Basic.hs) / [`BasicM.hs`](BasicM.hs) | Entry ticks, local `let` sharing, captured locals, unused bottoms |
| [`Guards.hs`](Guards.hs) / [`GuardsM.hs`](GuardsM.hs) | Ordered equations, `case` guards, literal patterns, short-circuit booleans |
| [`Lists.hs`](Lists.hs) / [`ListsM.hs`](ListsM.hs) | List combinators, reversal and map-fusion contrasts, infinite streams |
| [`ListPatternMatching.hs`](ListPatternMatching.hs) / [`ListPatternMatchingM.hs`](ListPatternMatchingM.hs) | Overlapping vs. disjoint list equations and case-based `take` |
| [`InsertionSort.hs`](InsertionSort.hs) / [`InsertionSortM.hs`](InsertionSortM.hs) | Stable insertion sort reusing the untouched sorted suffix |
| [`MergeSort.hs`](MergeSort.hs) / [`MergeSortM.hs`](MergeSortM.hs) | Stable bottom-up merge sort with pairwise run merging |
| [`NewtonRaphson.hs`](NewtonRaphson.hs) / [`NewtonRaphsonM.hs`](NewtonRaphsonM.hs) | Lazy square-root stream with absolute and relative stopping tests |
| [`BatchedLazy.hs`](BatchedLazy.hs) / [`BatchedLazyM.hs`](BatchedLazyM.hs) | Persistent two-list FIFO queue with lazy rotation in `dequeueM` |
| [`Datatypes.hs`](Datatypes.hs) / [`DatatypesM.hs`](DatatypesM.hs) | Recursive `Tree`, non-regular `Nested`, infinite `grow`, demand generators |
| [`Records.hs`](Records.hs) / [`RecordsM.hs`](RecordsM.hs) | Record selectors, infix `:*:`, `Maybe` and pair fields in nested data |
| [`HigherKinded.hs`](HigherKinded.hs) / [`HigherKindedM.hs`](HigherKindedM.hs) | Higher-kinded fields, `Fix`, `Nest`, `Mixed`, infinite `forest`/`nested` |
| [`Shared.hs`](Shared.hs) / [`SharedM.hs`](SharedM.hs) | Top-level monadic values (`seedM`, polymorphic `sharedM`) and their sharing caveat |

### Focused Translation-Shape Modules

These five pairs highlight specific code-generation rules and back
semantic reference cases under their `manual-*` selectors:

| Source / Translation | Selector | What to inspect |
| :--- | :--- | :--- |
| [`ThunkArguments.hs`](ThunkArguments.hs) / [`ThunkArgumentsM.hs`](ThunkArgumentsM.hs) | `manual-thunk-arguments` | Direct thunk reuse across arguments and fields vs. computed `M.lazy` suspensions |
| [`ThunkMatching.hs`](ThunkMatching.hs) / [`ThunkMatchingM.hs`](ThunkMatchingM.hs) | `manual-thunk-matching` | Thunk identity in `case` and pattern guards; local polymorphic/dictionary sharing |
| [`ScopedAnnotations.hs`](ScopedAnnotations.hs) / [`ScopedAnnotationsM.hs`](ScopedAnnotationsM.hs) | `manual-scoped-annotations` | Scoped type annotations on `case`/guard subjects under a shadowing `forall` |
| [`ConstructorEquations.hs`](ConstructorEquations.hs) / [`ConstructorEquationsM.hs`](ConstructorEquationsM.hs) | `manual-constructor-equations` | Shared constructor inspection across equations with ordered wildcard/variable guards |
| [`TerminalDo.hs`](TerminalDo.hs) / [`TerminalDoM.hs`](TerminalDoM.hs) | `manual-terminal-do` | Flat `do` blocks for conditionals vs. scoped annotations and branch-local `let` |

See [Testing and Validation](../README.md#testing-and-validation) for
reference-selector setup and the current runtime-check limitation; loading
checked-in `*M.hs` modules in GHCi works independently.

## Trying Examples in GHCi

With `MemoristANT` built, start GHCi from the repository root:

```sh
stack exec -- ghci -ignore-dot-ghci -package MemoristANT -package QuickCheck -i -iexamples examples/BasicM.hs
```

`-i -iexamples` resolves `Source` imports. Load one `*M.hs` module at a
time—each defines its own `Char` instances—using `:load` rather than
`:add`. Since `:load` clears `let` bindings, each snippet lists its setup.

### Local `let` sharing vs. the top-level caveat

In [`Basic.hs`](Basic.hs), `double x = x + x` and
`shared x = let y = double x in y + y`:

```haskell
import qualified Memorist.Memorist as M
let run :: M.Demand a => M.MemoristM a -> (a, Integer); run m = (M.value (M.eval1 m), M.toInteger (M.infcost m M.fullDemand))
run (M.fromPure1 doubleM (5 :: Int))
-- (10,1)
run (M.fromPure1 sharedM (5 :: Int))
-- (20,2)
```

`sharedM` evaluates `doubleM x` once and reuses its thunk across `y + y`,
taking `2` ticks (`sharedM` + `doubleM`) instead of `3`.

Top-level values do not share across calls. In [`Shared.hs`](Shared.hs),
`seed = double 5`, `first x = seed + x`, and `second x = seed + x`:

```haskell
:load examples/SharedM.hs
import qualified Memorist.Memorist as M
let run :: M.Demand a => M.MemoristM a -> (a, Integer); run m = (M.value (M.eval1 m), M.toInteger (M.infcost m M.fullDemand))
run (do a <- M.fromPure1 firstM (5 :: Int); b <- M.fromPure1 secondM (5 :: Int); pure (a + b))
-- (30,4)
```

Under call-by-need semantics, `seed` would run once for `3` ticks in
total. Because `seedM :: M.MemoristM Int` is an uncached monadic action,
running both functions takes `4` ticks in total.

### Finite demand on an infinite stream

In [`Lists.hs`](Lists.hs), `stream n = n : stream (n + 1)` builds an
infinite list. Apply a finite `L.ListD` demand ending in `M.Skip` directly
with `M.infcost'`:

```haskell
:load examples/ListsM.hs
import qualified Memorist.Memorist as M
import qualified Memorist.Data.List as L
let oneCell = L.ConsD (M.Need (5 :: Int)) M.Skip
let twoCells = L.ConsD (M.Need (5 :: Int)) (M.Need (L.ConsD (M.Need 6) M.Skip))
M.toInteger (M.infcost' (M.fromPure1 streamM (5 :: Int)) oneCell)
-- 1
M.toInteger (M.infcost' (M.fromPure1 streamM (5 :: Int)) twoCells)
-- 2
```

Demanding one or two cells takes `1` or `2` ticks without forcing the
rest of `streamM 5`. Inside Haskell, `replicateM` (`take n (repeat x)`)
in the same module bounds an infinite producer similarly.

### Partial vs. full demand on a lazy queue

[`BatchedLazy.hs`](BatchedLazy.hs) stores a FIFO queue in two lazy lists.
Because `dequeueM` suspends `checkM` in the pair's second field, reading
only the dequeued element skips reversing the rear list:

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

Skipping the tail queue takes `1` tick (`dequeueM` alone); demanding the
full result triggers `checkM`, `reverseRearM`, and three `rev` calls for
`6` ticks in total.

## Regenerating Checked-In Translations

After changing an example source or the translator, refresh every `*M.hs`
file from the repository root:

```sh
make -C examples
```

[`Makefile`](Makefile) rebuilds `cost-translate` and `MemoristANT:lib`,
regenerates every `*M.hs` file, and runs
[`checks/DatatypesSample.hs`](checks/DatatypesSample.hs). Companion
`*M.hs.log` files are ignored by Git.
