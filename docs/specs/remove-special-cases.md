# Remove example-specific special cases and test-harness leakage

## Goal and execution contract

Eliminate example-driven special cases, ad-hoc patches, hardcoded runtime-example
dependencies, and test-harness leakage from `src/`. Replace them with clean,
general translation rules verified through strict public-seam TDD.

Implement this specification phase by phase, regenerate the examples, validate
each phase, and repeat independent full-branch reviews until the final tested
commit passes both Spec and Standards review with no unresolved actionable
findings.

Use established software-engineering practice and evidence from the
implementation, tests, and small compiled experiments to settle implementation
details. Prefer the simplest general solution that satisfies the requirements.
Several phases below include explicit **design gates** where removing special
cases changes supported-library boundaries or polymorphic-sharing architecture.
Before coding past a design gate, prototype and verify each competing option
end-to-end (parses, typechecks against `MemoristANT`, and preserves intended
semantics), then ask the user with the competing choices, evidence, and your
recommendation. Continue independent work while awaiting that decision. An
unresolved choice or unavailable required check is a blocker, not completion.

This file is the specification for a fresh `/goal` session; the preceding
conversation is not required.

## Starting point

- Fixed review base (`BASE`): `2084dd1975defe726242b5bc0164731a7e8165b3`.
- Create a feature branch from clean `main` containing this specification. Keep
  the specification commit in the branch. Confirm that `BASE` is an ancestor and
  inspect any intervening changes before editing. Keep `BASE` fixed throughout
  the review loop; review the entire `BASE..HEAD` range after every fix.
- Record a clean baseline run of `sh scripts/validate.sh`,
  `sh scripts/stack-test.sh`,
  `sh scripts/stack-test.sh --test-arguments="--known-failures"`, and
  `sh scripts/stack-test.sh --stack-yaml integration/stack.yaml cost-translate-integration`
  before changing behavior, or reuse verified baseline logs if available.

## Architectural boundary: what is genuinely runtime-imposed

Only the public interface of the pinned `MemoristANT` submodule (`hs-pbt/`) is
an external contract:

- Core monad and thunks (`Memorist.Memorist`): `Th`, `MemoristM`, `lazy`,
  `force`, `tick`, `Repr`, `Demand`, `LBoundDemand`, `DemandArb`, `ReprDemand`,
  `ReprDemandArb`, `MaybeT`/`MaybeD`, `PairT`/`PairD`, and built-in instances
  for `()`, `Bool`, `Int`, `Integer`, `Float`, `Double` (note: `hs-pbt` omits
  `Char`).
- List representation (`Memorist.Data.List`): `ListT`, `ListD`, and their
  instances.

Everything outside that boundary — especially importing `Memorist.Example.List`,
hardcoding test fixture filenames in `src/`, single-identifier collision
patches, single-type dictionary bypasses, narrow syntactic shape matchers, and
post-hoc AST-layout rewriters — is translator-side special-casing and is in
scope for removal or principled replacement.

## Required TDD and anti-special-case discipline

Follow the `tdd` skill on every slice, with five rules designed specifically to
prevent new special cases from creeping back in:

1. **Test only at the public seam.** After Phase 1, `test-suite
   cost-translate-test` must depend only on the public `cost-translate` library
   (`Cost.Translate`: `translateFile`, `generatedName`), never on
   `cost-translate:translator-internal`. No test-only exports, fixture
   filenames, or attestation helpers may live in `src/`.
2. **Triangulate across families, never single witnesses.** Every red test for
   a general rule must exercise multiple unrelated points along every axis it
   claims to support:
   - Name hygiene: test collisions against *every* generated support and runtime
     name (`Foldable`, `Scalar`, `GeneratedDemand`, `RepOf`, `DemOf`, `ReprK`,
     `DemandK`, `GeneratedK`, `ShapeK`, `SharingStep`, `List`, `Maybe`, `Pair`,
     plus fresh identifiers), not just `Foldable`.
   - Types and constraints: test multiple unrelated classes and types (`Num
     Double`, `Fractional Float`, `Eq Char`, `Ord Bool`, user ADTs), not just
     `Num Int`/`Num Integer`.
   - Arity and syntax: test multiple arities (0, 1, 2, 3), multiple type
     variables, non-trivial subexpressions (`n + 1`, `work n`, `error msg`)
     rather than bare variables or literals, and randomized non-`Example`
     module/file names.
3. **Add grammar-based / property-based differential tests.** Add a QuickCheck
   generator (in `test/`) for small pure Haskell modules in the supported
   subset (random module names, ADTs, `let`/`where`, polymorphic/constrained
   bindings, guards, `case`, calls) that verifies through `translateFile`:
   - GHC accepts the generated module (`ghc -fno-code`).
   - `abstract (value (eval1 m)) == pureValue` (value equivalence).
   - Call-by-need sharing and demand laws hold (forcing a shared local twice
     adds 0 ticks on the second force; `Skip` demands do not force skipped
     fields; alpha-renaming preserves cost).
4. **Assert behavior, not output AST layout.** Replace implementation-coupled
   AST-shape assertions with semantic assertions (compilation, values, ticks
   under partial/full demands, sharing identity).
5. **Enforce an anti-special-case review gate.** Reject any diff that
   introduces:
   - Test fixture names or test-only exports in `src/`.
   - Single-identifier collision patches (`"Foldable"`), single-type bypasses
     (`intTy || integerTy`), or example-module imports (`Memorist.Example.List`).
   - Arity-1, 1-tyvar, 1-equation, bare-variable, or literal-only recognizers
     not grounded in an explicit, documented language-subset boundary.
   - Duplicate built-in tables or spelling-only name checks (violating ADR 0002).
   - Silent fallback chains (`<|>`, `fromRight Nothing`, `either (const [])`)
     masking unsupported cases instead of handling them uniformly or reporting
     a clear diagnostic.

## Phased implementation sequence

Complete each phase in vertical red -> green slices, validating after every
phase before moving on.

---

### Phase 1: Remove test-only attestation and fixture staging from `src/` (Settled)

This phase is already decided by the user: remove test-only attestation and
staging from `src/` completely, and sever `test/` from `translator-internal`.

#### 1.1 Changes in `src/`

- Delete `src/Cost/AcceptedOptions.hs` (67 lines).
- Delete `src/Cost/AcceptedSource.hs` (79 lines).
- Simplify `src/Cost/Translate/Frontend/Prepare.hs`:
  - Remove `import Cost.AcceptedSource`.
  - Change `generate :: FilePath -> String -> IO (Either Diagnostic String, String)`.
  - Replace `(accepted, receipt) <- acceptedSummary session summary` with
    `parsed <- parseModule summary` and return
    `generateChecked file targetModule flags parsed` directly (drop the unused
    `session <- getSession` in `generate`).
- Simplify `src/Cost/Publication.hs`:
  - Narrow exports to `(translateFile, generatedName)` — matching
    `public/Cost/Translate.hs`.
  - Delete `Publication`, `publicationSyntax`, `stageAndTranslate` (which
    hardcodes `"Example.hs"`), `verifyOrigin`, and `translateAccepted`.
  - Have `translateFile` invoke `generate source (takeBaseName output)` and
    `publishCandidate` directly.
  - Remove all now-unused imports (`IOException`, `void`, `Cost.AcceptedSource`,
    `GHC`, `canonicalizePath`, `copyFile`, `takeFileName`).

#### 1.2 Changes in `cost-translate.cabal`

- In `library translator-internal`: remove `Cost.AcceptedOptions` and
  `Cost.AcceptedSource` from `other-modules`. Keep the `library
  translator-internal` stanza so `public/Cost/Translate.hs` remains the sole
  public facade and `test/compiler_preflight.py:51` stays intact.
- In `test-suite cost-translate-test`:
  - Remove `cost-translate:translator-internal` from `build-depends`.
  - Remove `AcceptedOptionsChecks` from `other-modules`.

#### 1.3 Changes in `test/`

- Delete attestation-only test files:
  - `test/AcceptedOptionsChecks.hs`.
  - `test/generated-functions/PublishOriginMutation.sh`.
  - `test/generated-construction/OriginCPP.hs`.
- `test/ReferenceFailure.hs`: replace `import Cost.Publication (isCompilerPanic)`
  with a local `isCompilerPanic` helper using `GHC.Settings.Config
  (cProjectVersion)`.
- `test/GeneratedFunctions.hs`: remove `import Cost.Publication (Publication,
  publicationSyntax)` and `checkAcceptedFunctions`; keep
  `checkTopLevelFunctions :: FilePath -> FilePath -> IO ()`.
- `test/GeneratedConstruction.hs`:
  - Remove `import Cost.Publication (Publication, verifyOrigin)` and unused
    `session <- getSession`.
  - Change `checkGeneratedConstructionWithOrigin :: [FilePath] -> FilePath -> IO ()`
    and `constructionReportsWithOrigin :: [FilePath] -> FilePath -> IO [String]`
    to take the test's staged origin file paths directly and match
    `ml_hs_file (ms_location summary)` against canonicalized `originPaths`
    locally inside `test/`.
- `test/generated-functions/PublishMissing.sh`: add an optional
  `FUNCTION_SPECIMEN_HELPER` copy (when set, copy into
  `"$sandbox/OriginHelper.hs"`) so `origin-helper` runs without
  `PublishOriginMutation.sh` and `docs/source-policy.md:57` stays accurate.
- `test/ReferenceRunner.hs`:
  - Replace `import Cost.Publication (stageAndTranslate)` and
    `import AcceptedOptionsChecks` with `import Cost.Translate (translateFile)`.
  - In `runReferenceCase`, call `stageSource fixture sandbox` for both
    `generated` and `reference`, compute `stagedSource` and `stagedPaths` in
    `test/`, call `translateFile stagedSource generatedOutput`, then run
    `checkTopLevelFunctions stagedSource generatedOutput` and
    `checkGeneratedConstructionWithOrigin stagedPaths generatedOutput`.
  - In `checkSourceScopeLifecycle`:
    - Remove `checkAcceptedOptions`, the `snapshot`/`options`/`path` mutation
      loop, `checkChangedInclude`, and `checkAcceptedCPP`.
    - Keep `checkPackageEnvironmentLifecycle`, `source-map` + strict standalone
      `checkGeneratedConstruction`, `manual-thunk-arguments` + `-O0`/`-O2`
      checks, `origin-term`, `origin-helper` (via `PublishMissing.sh` +
      `FUNCTION_SPECIMEN_HELPER`), and `origin-section`.
    - Add a small standalone CPP rejection check against
      `checkGeneratedConstruction` so the `"preprocessed source"` branch in
      `test/ConstructionSyntax.hs:40` keeps direct test coverage.

#### 1.4 Phase 1 completion criteria

- `sh scripts/validate.sh`, `sh scripts/stack-test.sh`, and the integration
  suite pass with zero regressions.
- No file in `test/` imports `Cost.Publication` or depends on
  `translator-internal`.
- No file in `src/` mentions `"Example.hs"` or test staging/attestation.

---

### Phase 2: Eliminate single-example patches, dead entries, unconditional boilerplate, and inconsistent identity matching (Settled)

#### 2.1 General name hygiene (remove `"Foldable"` patch and ad-hoc hiding lists)

- Remove the single-name collision hack in `src/Cost/Translate/Names.hs:12`:
  `"Foldable" | suffix == "T" -> "FoldableRepresentation"`.
- Replace it with a general collision-avoidance mechanism covering *all*
  generated support/runtime type, class, constructor, and value names (`Scalar`,
  `FoldableT` if retained, `GeneratedDemand`, `RepOf`, `DemOf`, `ReprK`,
  `DemandK`, `GeneratedK`, `ShapeK`, `SharingStep`, `ShareProject`, `ShareKeys`,
  etc.) so user datatypes and bindings named after *any* support symbol compile
  cleanly.
- Replace the hand-picked 9-name `isPreludeExport` hiding list
  (`src/Cost/Translate/Frontend/Sections.hs:118-130`) and the manual 31-name
  `fixedReservedNames` list (`src/Cost/Translate/Frontend/Allocation.hs:175-210`)
  with systematic conflict handling (for example, hiding generated top-level
  names or qualifying `Prelude`, and deriving reserved names from emitted
  support declarations).
- Drive with a parameterized red test checking collisions against every support
  identifier.

#### 2.2 Single source of truth for built-in identity (ADR 0002)

- Remove dead unreachable entries in `src/Cost/Translate/Frontend/Resolve.hs:40,45,47-48`
  (`GHC.Internal.Base.foldr`, `GHC.Internal.List.foldl`,
  `GHC.Internal.List.concatMap`, all shadowed by `Data.Foldable` under
  `Prelude`-only imports).
- Consolidate scattered, incompatible built-in identification into one registry
  module that matches by resolved GHC identity (`Name`, `TyCon`, `Module` /
  wired-in constants), eliminating:
  - Unqualified occurrence-string matching in:
    - `src/Cost/Translate/Frontend/Signatures.hs:78-90` (11 typeclasses).
    - `src/Cost/Translate/Datatypes/Types.hs:50,74` (6 primitive types).
    - `src/Cost/Translate/Kinds.hs:65-68` (6 built-in kinds).
    - `src/Cost/Translate/Frontend/Prepare.hs:166` (4 numeric literal types).
  - `"GHC."` module-name prefix matching in `src/Cost/Translate/Validation.hs:92-97`.
  - Duplicated scalar/container/class tables across `Validation.hs`,
    `Datatypes/Types.hs`, `Datatypes/DemandSupport.hs`, `Frontend/Signatures.hs`,
    and `Sharing/Specialization.hs`.
  - The assumption in `src/Cost/Translate/Datatypes/Types.hs:69` (`promotedName`)
    that every non-local promoted constructor lives in `Prelude.`.

#### 2.3 On-demand support emission (no unconditional boilerplate or orphan `Char` spam)

- Stop unconditionally emitting `scalarSupport`, `foldableSupport`,
  `charSupport`, `generationSupport`, and `builtinDemandSupport` into every
  generated module (`src/Cost/Translate/Frontend/Sections.hs:38-41`,
  `src/Cost/Translate/Datatypes/Assembly.hs:37-46`).
- Emit each support declaration block only when actually referenced by the
  generated module's datatypes or translated bindings (so `examples/BasicM.hs`
  contains no unused `FoldableT`, `GeneratedDemand`, `Memorist.Example.List`,
  or orphan `Char` instances).
- Check whether orphan `Char` instances (`src/Cost/Translate/Datatypes/CharSupport.hs`)
  can be emitted only when `Char` appears in datatype conversions/demands, and
  verify whether loading multiple generated modules together in GHCi works when
  they do not use `Char`.

#### 2.4 Uniform `error` and `undefined` handling

- Replace the literal-string-only special case for `error` in
  `src/Cost/Translate/Frontend/Emit.hs:301-303` and the separate hardcoded
  `undefined` in `src/Cost/Translate/Frontend/Expression/Thunks.hs:76` with
  uniform handling (for example, `error` forcing a `[Char]`/`ListT Char` thunk
  and calling `M.abstract`, or an explicit, documented boundary if non-literal
  `error` is intentionally unsupported — verify end-to-end before choosing).

---

### Phase 3: Eliminate `Memorist.Example.List` (`ML.*`) and bespoke `FoldableT` special cases (Design Gate)

#### Audit inventory to resolve

- `src/Cost/Translate/Frontend/Resolve.hs:30-53,85-100`: hardcodes `head`,
  `tail`, `filter`, `map`, `zipWith` to `Memorist.Example.List` (`ML.*`) — an
  example module in `hs-pbt`, not a standard library — and hardcodes `foldr`,
  `foldl`, `concatMap` to bespoke `foldrT`, `foldlT`, `concatMapT`.
- `src/Cost/Translate/Foldable.hs:8-90`: bespoke `FoldableT` class with only 3
  methods (`foldrT`, `foldlT`, `concatMapT`) and 3 closed instances (`L.ListT`,
  `M.MaybeT`, `M.PairT c`), with `concatMapDefault` secretly calling
  `ML.appendM` while `(++)` is unsupported in source code.
- `src/Cost/Translate/Frontend/Sections.hs:106`: hardcodes
  `import qualified Memorist.Example.List as ML`.
- `src/Cost/Translate/Primitive.hs:20-43` & `src/Cost/Translate/Callable.hs:23-29`:
  closed 17-operator binary table + unary `NegApp` + hardcoded `(.)`.
- Closed container limit (`[]`, `Maybe`, boxed 2-tuple `(,)` only — no 3-tuples
  or `Either`) across `Datatypes/Types.hs`, `Datatypes/BuiltinDemand.hs`,
  `Kinds.hs`, `ConstructorSites.hs`, `Match/Pattern.hs`, `Patterns.hs`,
  `ModulePlan.hs`, and `Sharing/`.

#### Required design gate

Because removing `Memorist.Example.List` and `FoldableT` changes ADR 0003,
`README.md`, `examples/Lists.hs`, and reference cases, investigate and verify
end-to-end implementable options before editing, then ask the user to choose.
Candidate options to evaluate (verify each compiles and passes cost/value
semantics):

1. **Pure core boundary (no `ML.*`, no `FoldableT`):** Remove all
   `Memorist.Example.List` bindings and `FoldableT` completely. Built-in support
   covers only core runtime datatypes (`[]`, `Maybe`, tuples) and scalar
   primitives; users define list/higher-order helpers in their source module
   (just as they already do for `(++)`, `take`, `reverse`, `abs`, `not`).
2. **Translator-owned library module (no `ML.*`):** Replace
   `Memorist.Example.List` and ad-hoc `FoldableT` with a clean, self-contained
   translated standard-prelude support mechanism (generated from pure Haskell
   definitions by the translator itself or defined as an explicit library
   contract, emitting only referenced helpers).
3. **Tuple / container generalization decision:** Determine whether tuples should
   generalize beyond boxed arity 2 (or stay explicitly documented at the
   `MemoristANT` runtime boundary since `hs-pbt` only defines `PairT`/`PairD`).

After the user selects the boundary, implement it via public-seam TDD, update
ADR 0003 / `README.md` / `CONTEXT.md` / `examples/`, and remove any obsolete
built-in-replacement fixtures.

---

### Phase 4: Replace the 7-way local sharing cascade, `Producer.hs`, `Specialize/`, and single-example sharing patches with a unified design (Design Gate)

#### Audit inventory to resolve

Currently `src/Cost/Translate/Frontend/Emit.hs:195-265` cascades through **seven**
overlapping, narrowly-gated local-value sharing paths, preceded by a 544-line
1-tyvar helper specialization pass:

1. `nativeAlias` (`src/Cost/Translate/Frontend/LocalValues.hs:288-298`): 1
   unguarded RHS without locals when `nativeSharing` succeeds.
2. `constructorPayload` (`src/Cost/Translate/Frontend/Polymorphic.hs:68-288`):
   - Parallel `OriginalPayload` (kinds restricted to `Type` and `Type -> Type`
     by `payloadKind`, lines 181–188) vs. bolted-on `CheckedPayload` (gated on
     `nativeSharing == Right Nothing`).
   - `planPayload` (lines 212–255) recognizes only `HsIf`, saturated vanilla
     constructors, `ProducerCall`, and unary calls to `payloadFunction` (lines
     273–287: external arity-1 functions of exact type `forall (a :: Type). a -> a`).
   - Entire `src/Cost/Translate/Sharing/Producer.hs` (131 lines) +
     `producerPayload` (`Polymorphic.hs:256-271`) + `LiberalTypeSynonyms`
     trigger (`Sections.hs:70`) + worker plumbing (`Frontend/Module.hs:111-126`):
     matches only a local 0-arg `x = f arg` with 1 lifted tyvar calling a
     `NonRecursive` 1-equation top-level 1-arg constructor-only function whose
     body has zero type annotations and whose non-generalized fields are
     literally `HsVar formal`.
   - Asymmetric unused-payload validation exception (`Polymorphic.hs:398-410`).
3. `plannedSpecializations` (`src/Cost/Translate/Sharing/Specialization.hs` +
   `src/Cost/Translate/Sharing/Residual.hs`):
   - `Residual.hs:161-163`: hardcoded `Num Int` / `Num Integer` bypass without
     checking `checkedGivens`.
   - `Residual.hs:101-107`: `inferKey [[key]]` singleton exception for 1
     constrained variable instantiated to 1 unnameable owner variable.
   - `Specialization.hs:60-90`: `genericSharing` splits into two incompatible
     algorithms for `length vars > 1` vs. `[variable]`.
   - `Specialization.hs:146-160,248-272`: closed `Foldable` (`[]`/`Maybe`/`(,) _`)
     and constructor (`datatypes ++ [maybeTyCon, listTyCon, tupleTyCon Boxed 2]`)
     matchers.
   - Silent `Left` collapse (`Residual.hs:115-117`: `fromRight Nothing`).
4. `phantomAllocation` (`Frontend/Polymorphic.hs:113-171`) +
   `phantomBranches` (`Sharing/Structural.hs:69-80`): bespoke `case` +
   `mapThunk` retagging solely for phantom-parameter datatypes.
5. `nativeSharing` (`Sharing/Native.hs`, `Schema.hs`, `Structural.hs`,
   `NativeSupport.hs`): `Void.absurd` + `mapThunk` + per-slot `map<Rep><idx>`,
   with `vacuousSharing` bypass (`Native.hs:83-88`), silent failure dropping
   (`Schema.hs:65-80`), and hardcoded `ListView`/`MaybeView`/`PairView`.
6. `sharedAt` (`Frontend/LocalValues.hs:352-384`, `Sharing/Support.hs`).
7. `sharedAtBy` (`Sharing/Reflected.hs`, `Keys.hs`, `Projection.hs`,
   `Paths.hs`): runtime `Typeable` reflection with closed 5-constructor
   `SharingStep`, shortest-path heuristic, and `-1`/`-2` thunk-name delimiters.
8. Pre-pass `src/Cost/Translate/Specialize/` (`Specialize.hs`, `Analysis.hs`,
   `Selection.hs` — 544 lines): specializes only local helpers with **1**
   constrained lifted tyvar and **1** distinct outside instantiation type (must
   be scalar or bare outer tyvar), greedy non-backtracking order, plus a
   dedicated singleton-recursive-group span-containment special case.

#### Required design gate

Replacing these passes is a core PL-architecture decision (and interacts with
the 27 catalogued known failures in `test/ReferenceSelection.hs`). Before
rewriting, build small compiled prototypes against `MemoristANT` to validate
competing uniform designs end-to-end (at `-O0` and `-O2`), then present the
options, evidence, and recommendation to the user. Evaluate:

1. **Single uniform sharing mechanism** (or an explicit, minimal 2-tier model:
   e.g., monomorphic `M.lazy` sharing + one uniform general mechanism for
   polymorphic/constrained locals, with no syntactic payload/producer/phantom
   special cases and no 1-tyvar helper specialization pass).
2. **Explicit subset boundary for polymorphic/constrained local values**: where
   a truly uniform type-safe encoding in `MemoristM` does not exist for a
   polymorphic or dictionary-indexed construct, fail cleanly with a
   source-located diagnostic rather than stacking syntactic heuristics.

Every surviving sharing mechanism must pass triangulated tests across multiple
type variables, multiple classes (`Num`, `Fractional`, `Eq`, `Ord`, `Integral`,
etc.), multiple scalar/ADT types, arbitrary expressions, and randomized modules.

---

### Phase 5: Strip example-driven AST-layout and micro-optimization heuristics (Verify Semantics / Scope Gate)

#### Audit inventory to resolve

Inspect each heuristic below and separate **pure AST-layout cosmetics** (remove
outright and replace AST-shape tests with semantic tests) from **heuristics that
affect observable ticks/forces/laziness** (replace with a clean general rule or
confirm scope with the user):

- `src/Cost/Translate/Frontend/Expression/Arguments.hs:99-125`:
  `matchInlineableShortBind` — post-processes emitted `GhcPs` AST looking for a
  2-statement `do { x <- M.lazy e; f ... x }` to rewrite into `M.lazy e >>= f`.
  Pure layout cosmetic; remove and update `test/ConstructorLayoutChecks.hs` /
  `test/GeneratedSyntax.hs` to check semantics rather than short-bind syntax.
- `src/Cost/Translate/Frontend/Expression/Arguments.hs:80-93` (`fieldAction`):
  pure-scalar argument hoisting out of saturated non-selector calls inside
  constructor fields. Verify whether AnT/cost semantics require hoisting or
  whether uniform field preparation suffices.
- `src/Cost/Translate/Frontend/Expression/Evidence.hs` + `Scalar.hs` +
  `Values.hs` + `Conditions.hs`: brittle GHC-internal `HsWrap (WpCompose
  (WpEvApp ...) (WpTyApp ...))` and `[primUnit, ghcInternalUnit, bignumUnit]`
  evidence certification, `strictTree`, `constantCondition`,
  `emitBoolCondition`. Verify with compiled experiments what minimal general
  rule preserves strict-scalar and short-circuit boolean cost semantics without
  matching internal GHC typechecker wrapper trees.
- `src/Cost/Translate/Frontend/Strict.hs` + `src/Cost/Translate/Frontend/Prune.hs`:
  Core `exprIsHNF` + `WpEvLam` WHNF-avoidance heuristic for `let !x = ...` and
  binding-count-based double emission (`Prepare.hs:137-142`). Verify whether
  uniform strict-binding lowering (or a clean general rule) preserves semantics.
- `src/Cost/Translate/Frontend/Patterns.hs:129-168,221-235` &
  `Frontend/ModulePlan.hs:74`: `soleRoute` / `uniqueExit` / synthetic
  `"match exit"` probe and hardcoded `exhaustive` table
  (`[["L.NilT","L.ConsT"], ["M.NothingT","M.JustT"], ["False","True"]]` +
  `"M.PairT"`). Derive constructor exhaustiveness generally from GHC's `TyCon`
  (`tyConDataCons`) rather than a hardcoded string table, and confirm whether
  `soleRoute` is required for cost/demand semantics or only cosmetics.
- `src/Cost/Translate/Frontend/Match/Fallback.hs:16-59`: syntactic `HsVar` count
  and narrow tail-inlining whitelist. Confirm whether uniform continuation
  emission preserves cost/sharing semantics.
- `src/Cost/Translate/Frontend/Emit.hs:323-327` + `Expression/Thunks.hs:119-133`:
  `scopedAnnotation` `let`-alias special case in `withMatchThunk`. Check why
  scoped type annotations needed it and handle scoped annotations uniformly.
- `src/Cost/Translate/Frontend/NamePlan.hs:118-135`: `"Value"` operand-naming
  suffix heuristic for bare variable arguments of `saturatedPrimitive`. Simplify
  to uniform temporary naming.

When removing layout heuristics, update or remove implementation-coupled AST
shape checks (`test/ConstructorLayoutChecks.hs`, `test/GeneratedSyntax.hs`,
`test/PaperScalarChecks.hs`, `test/ConditionChecks.hs`) so they assert
**observable values, ticks, partial demands, and sharing** rather than exact
temporary names or statement layouts.

---

## Regenerate, validate, and commit

After each phase (and on the final candidate commit), run the repository scripts
and pinned tools sequentially (never run overlapping Stack builds):

```sh
sh scripts/format-source.sh CHANGED_SRC_FILES...
sh scripts/check-source.sh
sh scripts/check-shell.sh
sh scripts/check-hlint.sh
make -C examples
sh scripts/validate.sh
sh scripts/stack-test.sh
sh scripts/stack-test.sh --test-arguments="--known-failures"
sh scripts/stack-test.sh --stack-yaml integration/stack.yaml cost-translate-integration
```

Inspect regenerated `examples/*M.hs` diffs and update `README.md`,
`examples/README.md`, `CONTEXT.md`, and affected ADRs (`docs/adr/`) so every
human-facing description reflects the new current behavior directly (no
changelogs or history logs in READMEs).

Compare known-failure results case-by-case against the recorded baseline (not
just counts), and report baseline failures separately from any intentional scope
changes or regressions.

Commit each coherent phase cleanly. Before final review, pin the committed
candidate `HEAD`, run the full validation suite on that exact commit, confirm
`make -C examples` leaves a clean working tree, and retain command logs.

## Review, fix, and repeat

Use the `code-review` skill's pinned-artifact workflow. Supply this file as the
Spec and repository instructions (`AGENTS.md`, `CONTEXT.md`, `docs/adr/`,
`docs/source-policy.md`) as Standards. Delegate two fresh, independent reviewers
for every round covering the full fixed `BASE..HEAD` range:

- **Spec reviewer:** verifies every phase's audit items were cleanly resolved or
  explicitly scoped by user decision, no example-specific special cases or
  silent fallback chains remain, `test/` depends only on the public
  `Cost.Translate` seam, and triangulated + property-based behavioral tests
  cover every surviving rule.
- **Standards reviewer:** verifies repository conventions, source limits, HLint,
  ShellCheck, `-Wall -Werror`, module boundaries, dead-code removal, naming
  clarity, and documentation accuracy.

Track all findings in a ledger outside READMEs. Fix confirmed actionable
findings, revalidate, commit, and repeat full-range reviews with fresh reviewers
until both reviewers pass with zero unresolved actionable findings on the final
validated `HEAD`.

## Completion

Finish only when all of the following hold:

- Phase 1 is complete (`AcceptedOptions.hs`, `AcceptedSource.hs`,
  `stageAndTranslate`, `"Example.hs"` in `src/`, and `test/`'s dependency on
  `translator-internal` are all gone).
- Phases 2–5 are complete, with every design gate explicitly settled by the
  user and reflected in code, tests, examples, and docs.
- Public-seam triangulated and property-based behavioral tests are in place and
  passing.
- Examples are regenerated with a clean working tree; `validate.sh`,
  `stack-test.sh`, known-failure comparison, and `cost-translate-integration`
  all pass (with baseline known failures clearly distinguished).
- Both final full-range reviews pass on the exact validated `HEAD` with no
  unresolved actionable findings.

Report the branch, fixed `BASE`, final `HEAD`, user-settled design decisions,
validation results, baseline/known-failure comparison, both review verdicts, and
log/report locations. If only the user can unblock a decision or check, state
the blocker and ask rather than claiming completion.
