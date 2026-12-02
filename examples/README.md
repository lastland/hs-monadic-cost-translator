# `cost-translate` Examples

These pure Haskell modules illustrate the supported subset documented in the [root README](../README.md).

Each source has a checked-in translation alongside it. For example, compare
[`Basic.hs`](Basic.hs) with [`BasicM.hs`](BasicM.hs) without building the translator.

### Introductory Modules

| File | Demonstrates |
| :--- | :--- |
| [`Basic.hs`](Basic.hs) | Function entry ticks, `let` sharing, unused bottoms |
| [`Guards.hs`](Guards.hs) | Ordered equations, guards in `case`, literal patterns, short-circuiting |
| [`Lists.hs`](Lists.hs) | List combinators, two reversals, left and right concatenation, map fusion, and finite prefixes of infinite streams |
| [`ListPatternMatching.hs`](ListPatternMatching.hs) | Compare overlapping and disjoint `maybeHead` and `zip` equations, and inspect the arithmetic in a case-based `take`, in the [generated translation](ListPatternMatchingM.hs). |
| [`InsertionSort.hs`](InsertionSort.hs) | Stable insertion sort with `insert` and `insertionSort` |
| [`MergeSort.hs`](MergeSort.hs) | Stable bottom-up merge sort with pairwise merging of sorted runs |
| [`NewtonRaphson.hs`](NewtonRaphson.hs) | Square-root approximation with absolute and relative stopping tests on a lazy stream |
| [`BatchedLazy.hs`](BatchedLazy.hs) | A persistent FIFO queue with two lazy lists and rotation when the front runs out |
| [`Datatypes.hs`](Datatypes.hs) | Recursive and nested datatypes, explicit demands, top-level values |
| [`Records.hs`](Records.hs) | Record fields and selectors, infix constructors, `Maybe` and pair fields |
| [`HigherKinded.hs`](HigherKinded.hs) | Higher-kinded fields, `Fix`, non-regular recursion, conversions |
| [`Shared.hs`](Shared.hs) | Monadic global values, dictionary-dependent values, global-sharing cost limitation |

### Focused Behavior and Code-Shape Modules

The root test suite (`cost-translate-test`) translates and tests these five files directly under their `manual-*` selectors:

| Source | Reference-test selector | Demonstrates |
| :--- | :--- | :--- |
| [`ThunkArguments.hs`](ThunkArguments.hs) | `manual-thunk-arguments` | Direct thunk reuse across arguments, fields, and callables vs. computed suspensions |
| [`ThunkMatching.hs`](ThunkMatching.hs) | `manual-thunk-matching` | Thunk identity preservation in `case` and pattern guards, plus polymorphic and dictionary sharing |
| [`ScopedAnnotations.hs`](ScopedAnnotations.hs) | `manual-scoped-annotations` | Scoped type annotations on `case` and guard subjects under shadowed `forall` binders |
| [`ConstructorEquations.hs`](ConstructorEquations.hs) | `manual-constructor-equations` | Shared constructor inspections across equations and source-ordered guard fallthrough |
| [`TerminalDo.hs`](TerminalDo.hs) | `manual-terminal-do` | Flat ordinary `do` blocks for function entry ticks and conditionals vs. scoped annotations |

From the repository root, run all five automated reference comparisons together:

```sh
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments='manual-thunk-arguments manual-thunk-matching manual-scoped-annotations manual-constructor-equations manual-terminal-do'
```

## Setup and Usage

### Building the Translator

Generated modules require a GHC 9.10.3 environment exposing `MemoristANT` and `QuickCheck`. The root Stack configuration provides both when the `hs-pbt/` submodule is initialized and built (see the [root README](../README.md) for prerequisites and setup):

```sh
stack build
```

### Regenerating All Examples

From `examples/`, run:

```sh
make
```

Make builds the translator and runtime with Stack, then regenerates every `*M.hs`
copy from its source. After changing a source or the translator, rerun this command
and include any changed translations in the same commit. Git ignores the companion
diagnostic logs (such as `BasicM.hs.log`).

On every push and pull request, the runtime-free CI job regenerates the text
without `hs-pbt/` and shows a Git diff if the checked-in copies are out of date,
while the Stack CI job runs the reference comparisons against the pinned
`hs-pbt/` submodule.

### Translating and Inspecting an Example

Translate and compile from the repository root while placing generated modules, logs, and compiler artifacts in a temporary directory `$work`. Because each generated module imports its source module qualified as `Source`, keep `-iexamples` on GHC's search path:

```sh
work=$(mktemp -d)
stack run cost-translate -- examples/Basic.hs "$work/Generated.hs"
stack exec -- ghc -v0 -fforce-recomp -package MemoristANT -package QuickCheck \
    -i -i"$work" -iexamples -outputdir "$work/objects" "$work/Generated.hs"
```

`cost-translate` writes `Generated.hs.log` next to the output path. If translation fails, `cost-translate` records the diagnostic in the log and exits non-zero without publishing or overwriting `Generated.hs`.

To explore a generated module interactively in GHCi:

```sh
work=$(mktemp -d)
stack run cost-translate -- examples/Basic.hs "$work/Generated.hs"
stack exec -- ghci -ignore-dot-ghci -v0 -package MemoristANT -package QuickCheck \
    -i -i"$work" -iexamples -outputdir "$work/objects" "$work/Generated.hs"
```

Inside GHCi, import the runtime and define `runInt` to evaluate a `MemoristM Int` computation and report its value and full-demand tick count:

```haskell
import Memorist.Memorist hiding (toInteger)
import qualified Memorist.Base.Thunk as MT
import qualified Memorist.Data.List as L
let runInt :: MemoristM Int -> (Int, Integer); runInt m = (value (eval1 m), MT.toInteger (infcost m fullDemand))
```

### Running a Compiled Driver

A standalone driver checks value equivalence against the pure source module with `correct` and measures demanded ticks with `infcost` (or `infcost'` when passing a concrete demand value instead of a demand function):

```haskell
module Main where

import Generated
import qualified Basic as Source
import Memorist.Memorist hiding (toInteger)
import qualified Memorist.Base.Thunk as MT

main :: IO ()
main = do
    print (correct (fromPure1 doubleM (5 :: Int)) (Source.double 5))
    print (MT.toInteger (infcost (fromPure1 doubleM (5 :: Int)) fullDemand))
```

Save the driver as `"$work/Main.hs"` after translating `Basic.hs`, then compile and run it:

```sh
stack exec -- ghc -v0 -package MemoristANT -package QuickCheck \
    -i -i"$work" -iexamples -outputdir "$work/objects" \
    "$work/Main.hs" -o "$work/check-example"
"$work/check-example"
```

It prints `True` and `1`.

Top-level values become monadic actions, such as `seedM :: MemoristM Int`.
Every source function retains its ordinary translated interface, including
functions that use those globals. No `Bindings` or `initialize` protocol is
required. Re-executing a global action does not retain its earlier result; see
the global-sharing cost limitation in the `Shared.hs` section below.

**Cost model summary**: Every translated function call (and generated record selector) charges 1 tick on entry, constructor allocation charges 0 ticks, and scalar operators add 0 entry ticks. All costs below are measured under `fullDemand` unless stated otherwise.

## Introductory Walkthroughs

### `Basic.hs`

| Call | Value | Cost |
| :--- | :--- | :--- |
| `fromPure1 doubleM (5 :: Int)` | `10` | `1` |
| `fromPure1 sharedM (5 :: Int)` | `20` | `2` |
| `fromPure1 capturedM (5 :: Int)` | `30` | `4` |
| `fromPure1 keepM (5 :: Int)` | `5` | `1` |

`shared` evaluates `double x` once and reuses its thunk across `y + y`. `captured` calls a local function `add` twice while sharing the captured thunk `y` (`1` outer tick + `1` `double` tick + `2` `add` ticks). `keep` never forces its unused bottom binding, so only `keep` ticks.

### `Guards.hs`

| Call | Value | Cost |
| :--- | :--- | :--- |
| `fromPure1 orderedM (5 :: Int)` | `5` | `2` |
| `fromPure1 guardedM (5 :: Int)` | `10` | `1` |
| `fromPure1 observedM (5 :: Int)` | `14` | `4` |
| `fromPure1 numericM (5 :: Int)` | `5` | `2` |
| `fromPure1 keepM (5 :: Int)` | `5` | `1` |

`ordered` skips the `[]` equation and the first guard of the cons equation before taking `otherwise`, never forcing the undefined tail. `guarded` combines a pattern guard and a `let` guard inside `case`. `observed` matches `Char` and `String` literal patterns, `numeric` falls through the numeric pattern `0` to the catch-all equation, and `keep` short-circuits `||` before its undefined right operand.

### `Lists.hs`

| Call | Value | Cost |
| :--- | :--- | :--- |
| `fromPure1 mappedM [5, 5 :: Int]` | `[6, 6]` | `2n + 2 = 6` |
| `fromPure1 foldedM [5, 5 :: Int]` | `10` | `2n + 2 = 6` |
| `fromPure1 summedFromLeftM (5 :: Int)` | `10` | `6` |
| `fromPure1 zippedM (5 :: Int)` | `10` | `4` |
| `fromPure1 scannedM (5 :: Int)` | `5` | `3` |
| `fromPure1 filteredM (5 :: Int)` | `5` | `4` |
| `fromPure1 observeM (5 :: Int)` | `6` | `4` |
| `fromPure1 restM (5 :: Int)` | `6` | `5` |
| `fromPure2 takeM (0 :: Int) (undefined :: [Int])` | `[]` | `1` |
| `fromPure2 replicateM (3 :: Int) (5 :: Int)` | `[5, 5, 5]` | `8` |
| `fromPure1 mapBumpUnfusedM [4, 1, 3 :: Int]` | `[6, 3, 5]` | `15` |
| `fromPure1 mapBumpFusedM [4, 1, 3 :: Int]` | `[6, 3, 5]` | `11` |

`replicate 3 5` takes three elements from the infinite list `repeat 5`. It costs one tick for `replicate`, four for `take`, and three for `repeat`. The final `take 0` returns `[]` without demanding another element of `repeat`; negative counts stop the same way.

`zipped`, `scanned`, and `filtered` never force their undefined list tails. `observe` reads the second element of the infinite `stream` producer via pattern matching, and `rest` reads it via `head` after `tail`. Evaluating `stream` under an explicit finite demand (`import Memorist.Data.List` for `ConsD`) charges only for the demanded prefix:

```haskell
infcost' (fromPure1 streamM (5 :: Int))
         (ConsD (Need 5) (Need (ConsD (Need 6) (Need (ConsD (Need 7) Skip)))))
-- Cost 3
```

`reverseAcc` traverses the input once; `reverseNaive` repeatedly appends a singleton to the end of the reversed tail. `concatRight` and `concatLeft` use the same `append`, but the right fold can start returning elements before it sees the end of the outer list. The map examples above compare two traversals with one traversal using a composed callback. `concatMapSingleton` and `concatOfMapSingleton` likewise compare `concatMap` with a separate `map` followed by concatenation.

`runningProducts` starts with `1` before inspecting its input. Feeding it the integers starting at `1` gives the infinite `factorials` stream. Demand a finite prefix: `factorialPrefix 6` returns `[1, 1, 2, 6, 24, 120]`.

### `InsertionSort.hs`

`insert` places a value before the first equal or larger element in a sorted list and reuses the remaining suffix. `insertionSort` sorts the tail recursively, then inserts the head. Inserting before a tie keeps equal elements in their original order.

In `insertM`, look for a single `case` on the list. Only its `ConsT` branch forces the two elements for `<=`. If the comparison succeeds, the new head points to the original list thunk; otherwise the new tail suspends the recursive `insertM` call.

| Call | Value | Cost |
| :--- | :--- | :--- |
| `fromPure2 insertM (2 :: Int) [1, 2, 4 :: Int]` | `[1, 2, 2, 4]` | `2` |
| `fromPure1 insertionSortM [3, 1, 2, 1 :: Int]` | `[1, 1, 2, 3]` | `13` |

### `MergeSort.hs`

`mergeSort` splits the input into singleton runs. Each pass merges neighboring runs and carries an odd final run into the next pass. On a tie, `merge` takes the element from the left run first. For example, `mergeSort [4, 1, 3, 1, 2]` returns `[1, 1, 2, 3, 4]`. Both generated sorts count function entries; the [handwritten sorts](../hs-pbt/src/Memorist/Example/ListSort.hs) count only element comparisons.

### `NewtonRaphson.hs`

`approximations n x` starts at `x` and repeatedly takes the Newton step `(x + n / x) / 2`. `sqrtNR` stops when two successive estimates differ by at most the tolerance; `relativesqrtNR` tests their ratio instead. Both take the initial guess, tolerance, and radicand in that order. `sqrtNRHalf` and `relativesqrtNRHalf` start at half the radicand.

The stopping rule determines how much of the stream is evaluated. With `guesses = 10 : 11 : 11.0625 : undefined`, `within 0.1 guesses` returns `11.0625`, while `relative 0.1 guesses` returns `11`. Neither needs the undefined tail. The [handwritten Newton example](../hs-pbt/src/Memorist/Example/NewtonRaphson.hs) also offers a starting guess using `logBase` and `(**)`, which are outside the translator's supported primitives. Its ticks count Newton steps rather than all function calls.

### `BatchedLazy.hs`

`enqueue` puts a new element on the rear list. When the front runs out, `check` makes the reversed rear the new front and clears the rear. `potential` is the length of the rear. To see a rotation, load `BatchedLazyM.hs` with the GHCi setup above:

```haskell
import qualified BatchedLazy as Q
let q = foldl Q.enqueue Q.empty [1, 2, 3 :: Int]
Q.potential q  -- 2
let result = abstract (value (eval1 (fromPure1 dequeueM q))) :: Maybe (Int, Q.Batched Int)
fmap (\(x, rest) -> (x, Q.potential rest)) result  -- Just (1, 0)
```

This version uses ordinary lazy lists and returns `Maybe (a, Batched a)`. The [strict batched queue](../hs-pbt/src/Memorist/Example/Queue/Batched.hs) uses a strict list representation, and the [banker's queue](../hs-pbt/src/Memorist/Example/Queue/Bankers.hs) uses strict length fields. Both representations are outside the supported subset. The [Memorist examples](../hs-pbt/src/Memorist/Example/) also provide queue trace generators, QuickCheck cost experiments, and explicit tick/force demos for the handwritten runtime.

In [`dequeueM`](BatchedLazyM.hs), the pair reuses the dequeued element's thunk.
Its second field suspends the call to `checkM`, including the allocation of
that call's queue argument. Reading just the element therefore does not
allocate the argument or inspect the remaining queue.

Here the allocation feeds only the final argument, so the field can use
`>>= checkM`. A short binding can also stay inside the field when the call
uses the thunk elsewhere; in that case the translator keeps the named `do` binding.

### `Datatypes.hs`

`Datatypes.hs` defines `Tree`, the non-regular datatype `Nested`, and the infinite
producer `grow`. Its functions do not depend on the top-level value `sample`, so
they are directly callable:

```haskell
totalCheck :: MemoristM Int
totalCheck = fromPure1 totalM (5 :: Int)

-- correct totalCheck (5 :: Int) == True
-- infcost totalCheck fullDemand == Cost 4
```

| Call | Value | Cost |
| :--- | :--- | :--- |
| `totalM` at `5` | `5` | `4` |
| `deepM` at `5` | `11` | `6` |
| `growM` at `5` under `NodeD (Need 5) Skip Skip` | — | `1` |
| `sampleM` | `7` | `1` |

In [`sampleM`](DatatypesM.hs), `L.ConsT <$> M.lazy … <*> M.lazy …` builds a
list cell by allocating its head thunk, then its tail thunk. The nested
constructors in `More (End [7, 8, 9])` follow the same pattern: each child
allocation stays inside its parent's `M.lazy`. Allocating a thunk does not
evaluate it. `readNestedM` needs only the first list cell and its head; it
never forces the tail `[8, 9]`.

From the repository root, `make -C examples check-datatypes-sample` regenerates
this example and checks the full `M.runM sampleM` result from zero and a nested
nonzero starting name. The [check](checks/DatatypesSample.hs) expects exactly
four zero-cost thunks along the path to the list head and one advance of the
caller's name. The default `make` target runs this check too.

Constructor application is free, so `grow` charges one tick per demanded node. Source values convert to thunked representations with `reprM` and back with `abstract`:

```haskell
let converted = value (eval1
        (reprM (Source.Node (5 :: Int) Source.Leaf Source.Leaf)
            :: MemoristM (TreeT Int)))
case abstract converted :: Source.Tree Int of
    Source.Node n _ _ -> n  -- 5
```

The generated module also exports QuickCheck demand helpers `genTreeDemand`, `shrinkTreeDemand`, `genNestedDemand`, and `shrinkNestedDemand`.

### `Records.hs`

| Call | Value | Cost |
| :--- | :--- | :--- |
| `fromPure1 recordedM (5 :: Int)` | `10` | `3` |
| `fromPure1 pairedM (5 :: Int)` | `5` | `2` |
| `fromPure1 nestedM (5 :: Int)` | `5` | `3` |

`recorded` never forces the undefined `ignored` field; reading `payload` via the generated record selector `payloadM` charges 1 tick in addition to `recordedM` and `readBoxM`. `paired` matches the infix constructor `:*:` without forcing its second field, and `nested` combines `Maybe` and pair fields inside a non-regular datatype.

### `HigherKinded.hs`

| Call | Value | Cost |
| :--- | :--- | :--- |
| `fromPure1 observedM (5 :: Int)` | `5` | `3` |
| `fromPure1 listedM (5 :: Int)` | `5` | `3` |
| `fromPure1 taggedM (5 :: Int)`, abstracted | `Higher (Layer 5)` | `1` |

`observed` unwraps a `Fix`-shaped list, `listed` matches a `Higher f a` field applied to `[]`, and `tagged` wraps `Layer` inside `Higher`. Higher-kinded values convert between pure and thunked representations through `reprM` and `abstract`:

```haskell
let converted = value (eval1
        (reprM (Source.Higher (Source.Layer (5 :: Int)))
            :: MemoristM (HigherT LayerT Int)))
case abstract converted :: Source.Higher Source.Layer Int of
    Source.Higher (Source.Layer n) -> n  -- 5
```

`forest` (`Fix []`) and `nested` (`Nest []`) are infinite producers that can be tested with finite demands, and `Mixed f a` exercises non-regular recursion through a higher-kinded parameter.

### `Shared.hs`

| Direct program | Value | Source cost | Runtime cost |
| :--- | :--- | :--- | :--- |
| `firstM` at `5` plus `secondM` at `5` | `30` | `3` | `4` |
| `asIntM` at `0` plus `asIntegerM` at `0` | `(1, 2)` | `5` | `5` |
| `asIntM` at `0` plus `asIntM` at `0` | `2` | `3` | `4` |

```haskell
translated :: MemoristM Int
translated = do
    a <- fromPure1 firstM (5 :: Int)
    b <- fromPure1 secondM (5 :: Int)
    pure (a + b)
```

The source cost column retains the call-by-need specification: `first` and
`second` should share the work in `seed`. The runtime column records the current
action-based execution, which runs `seedM` twice. This discrepancy is a known
Memorist limitation tracked in
[issue #2](https://github.com/lastland/hs-monadic-cost-translator/issues/2), not
a change to the source tick policy.

The polymorphic binding `shared :: (Eq a, Num a) => a` evaluates
`expensive 18446744073709551616`. The literal overflows to `0` at 64-bit `Int`
(returning `1` in `1` tick) and stays non-zero at `Integer` (recursing once and
returning `2` in `2` ticks). The monadic action uses the selected dictionary on
each execution; it does not retain a result for repeated uses at the same type.

## Focused Behavior and Code-Shape Walkthroughs

For each module below, translate the file into `$work/Generated.hs`, load it in GHCi with the setup imports and `runInt` helper from [Translating and Inspecting an Example](#translating-and-inspecting-an-example), and evaluate the expressions shown. When checking thunk reuse, compare thunk names (`tname a == tname x`) and caller fresh-name progression (`next == nnext (tname x)` from `runM program nzero`).

### `ThunkArguments.hs` (`manual-thunk-arguments`)

`ThunkArguments.hs` contrasts direct thunk references with computed expressions across arguments, data fields, and higher-order callables:

- Passing an existing thunk variable `x`, parenthesized `((x))`, or type-annotated `(x :: a)` to a function, constructor (`Box`), record, tuple, list head, or `(:)` reuses that thunk directly without allocating a wrapper thunk or forcing `x`.
- Computed expressions (`bad x`, `keep x`) and explicit local bindings (`let shared = keep x`) allocate fresh `M.lazy` suspensions that remain unevaluated until demanded.
- Partially applied (`map (pair x) xs`) and composed (`map (pair x . keep) xs`) callables reuse the captured thunk `x` in every pair's first field while suspending `keep` for each element in `composedM`.

In GHCi:

```haskell
runInt (fromPure1 plainM (5 :: Int))
-- (42, 2)
runInt (fromPure1 annotatedM (5 :: Int))
-- (42, 2)
runInt (fromPure1 computedM (5 :: Int))
-- (42, 2)

let (res, next) = runM (do x <- lazy (error "unused" :: MemoristM Int); PairT a b <- tupleM x; pure (tname a == tname x, tname b == tname x, tname x)) nzero
let (sameA, sameB, xName) = value res in (sameA, sameB, next == nnext xName, MT.toInteger (costAnnot res))
-- (True, True, True, 1)
```

### `ThunkMatching.hs` (`manual-thunk-matching`)

`ThunkMatching.hs` exercises thunk identity preservation across `case` expressions and pattern guards (`pat <- expr`):

- Matching an existing thunk reference against a variable (`y`), wildcard (`_`), parenthesized reference, type-annotated reference, or `as`-pattern (`y@_`) preserves the subject's thunk identity (`tname`) without forcing bottom.
- Computed match subjects (`work x`, `bad x`) and explicit `let` bindings (`let bound = x`) allocate fresh `M.lazy` suspensions shared across uses of the bound variable.
- Unconstrained polymorphic local values reuse a single native thunk across
  `[Int]` and `[Bool]` instantiations. Top-level values such as `sharedEmpty`
  and `shared` are actions and have the global-sharing limitation above.

All functions are directly callable. Repeated demands involving global values
remain subject to the runtime limitation above:

```haskell
let (res, next) = runM (do x <- lazy (error "unused" :: MemoristM Int); PairT a b <- plainM x; pure (tname x, tname a, tname b)) nzero
let (xName, aName, bName) = value res in (aName == xName, bName == xName, next == nnext xName, MT.toInteger (costAnnot res))
-- (True, True, True, 1)

let (gRes, gNext) = runM (do x <- lazy (error "unused" :: MemoristM Int); PairT a b <- guardAliasM x; pure (tname x, tname a, tname b)) nzero
let (gxName, gaName, gbName) = value gRes in (gaName == gxName, gbName == gxName, gNext == nnext gxName, MT.toInteger (costAnnot gRes))
-- (True, True, True, 1)

runInt (do PairT a b <- fromPure1 computedCaseM (5 :: Int); (+) <$> force a <*> force b)
-- (20, 2)

```

### `ScopedAnnotations.hs` (`manual-scoped-annotations`)

`ScopedAnnotations.hs` exercises `case` and pattern-guard subjects carrying scoped type annotations (`(x :: a)` and `(shared :: a)`) inside an outer `forall a` when a nested local function declares a shadowing `forall a` (`inner :: forall a. a -> Int`) or a distinct `forall b`:

- For an existing parameter thunk, the generated code binds a plain Haskell
  alias (`let caseThunk0 = (x :: M.Th a)`) outside the inner `forall a`. The
  alias preserves `tname`, adds no allocation, force, or tick, and leaves unused
  bottom arguments suspended.
- Global action subjects use native suspensions at the outer match boundary.
  Both forms preserve the outer scoped type and dictionary selection (`Int`
  versus `Integer`), but global values retain the sharing limitation above.

Both parameter-only functions and factory functions are directly callable:

```haskell
runInt (fromPure1 caseParameterM (5 :: Int))
-- (1, 3)
runInt (fromPure1 guardParameterM (5 :: Int))
-- (1, 3)
runInt (fromPure1 caseParameterM (undefined :: Int))
-- (1, 3)
runInt (fromPure1 guardParameterM (undefined :: Int))
-- (1, 3)

runInt (fromPure1 caseFactoryM (5 :: Int))
-- (1, 3)
runInt (fromPure1 guardFactoryM (5 :: Int))
-- (1, 3)
runInt (fromPure1 caseFactoryM (5 :: Integer))
-- (2, 4)
runInt (fromPure1 guardFactoryM (5 :: Integer))
-- (2, 4)
```

### `ConstructorEquations.hs` (`manual-constructor-equations`)

`ConstructorEquations.hs` demonstrates how multi-equation functions compile to constructor inspections and ordered fallbacks:

- `choose` and `repeated` each inspect the list once. In `repeated`, a failed guard in the `ConsT` branch tries the next cons equation without forcing the outer list again.
- Wildcard and variable equations (`wildcard`, `variable`, and the local `pick` helpers in `guardedWildcard` and `guardedVariable`) keep their place. A guard can succeed on an undefined list when its equation does not inspect that list.

Translate `examples/ConstructorEquations.hs` and inspect `chooseM` in `"$work/Generated.hs"`:

```sh
work=$(mktemp -d)
stack run cost-translate -- examples/ConstructorEquations.hs "$work/Generated.hs"
rg -n -A 18 '^chooseM ' "$work/Generated.hs"
```

In GHCi:

```haskell
runInt (fromPure1 chooseM ([] :: [Int]))
-- (0, 1)
runInt (fromPure1 chooseM [5 :: Int])
-- (5, 2)
runInt (fromPure1 orderedM (5 :: Int))
-- (5, 3)
runInt (fromPure2 wildcardM True (undefined :: [Int]))
-- (7, 1)
runInt (fromPure2 guardedWildcardM True (undefined :: [Int]))
-- (7, 2)
runInt (fromPure2 guardedVariableM True (undefined :: [Int]))
-- (7, 3)
runInt (fromPure2 guardedWildcardM False ([] :: [Int]))
-- (0, 2)
runInt (fromPure2 guardedVariableM False (5 : undefined :: [Int]))
-- (5, 2)
```

### `TerminalDo.hs` (`manual-terminal-do`)

`TerminalDo.hs` demonstrates `do`-block splicing and scope boundaries for conditionals:

- In `choose c x y = if c then x else y`, the function entry `M.tick`, the `M.force` of the condition thunk, and the `if-then-else` share a single flat `do` block (`chooseM`).
- When an explicit type annotation encloses the conditional (`annotated`), the generated `do` block preserves the enclosing `:: M.MemoristM a` annotation and keeps the `else` branch's local `saved` binding scoped to that branch (`annotatedM`).

Translate `examples/TerminalDo.hs` and inspect `chooseM`, `localM`, and `annotatedM`:

```sh
work=$(mktemp -d)
stack run cost-translate -- examples/TerminalDo.hs "$work/Generated.hs"
rg -n -A 12 '^(chooseM|localM|annotatedM) ' "$work/Generated.hs"
```

In GHCi:

```haskell
runInt (fromPure3 chooseM True (5 :: Int) (undefined :: Int))
-- (5, 1)
runInt (fromPure2 ignoredFailureM True (5 :: Int))
-- (10, 3)
```

The generated `localM` keeps its shared `saved` binding in a `let` statement
inside the outer `do`. The entry tick, thunk allocations, and final call share
one block; type annotations and branch-local scopes remain intact.

## Source Conventions and Limitations

The example modules use syntactic forms required by the translator's supported subset:

- **Eta-expanded function bindings**: Definitions such as `mapped xs = map bump xs` are written with explicit parameters because a point-free binding `mapped = map bump` has syntactic arity 0 and would be treated as a value binding rather than a unary function.
- **Supported declarations and expressions**: Single-constructor wrappers use `data` (`newtype` is unsupported), conditionals use `if-then-else` (list comprehensions are unsupported), and negation in `ConstructorEquations.hs` uses `0 - y` because named `negate` is not a supported callable function head.
- **Warning and lint checks on `manual-*` sources**: When any `manual-*` selector runs, the test suite compiles its source file with `ghc -fno-code -Wall -Werror` and lints it with `hlint` (requiring `hlint` on `PATH`). Those five files include targeted `OPTIONS_GHC` and `HLINT` pragmas where the tested syntax intentionally shadows type variables (`ScopedAnnotations.hs`), parenthesizes references or annotations (`ThunkArguments.hs`, `ThunkMatching.hs`, `ScopedAnnotations.hs`), or uses `case`/`as`-patterns that HLint would otherwise simplify.
- **Generated output**: Candidates are typechecked before publication. Warning and lint checks cover representative fixtures, not every generated module; arbitrary generated output is not guaranteed to pass `-Wall -Werror` or HLint.
