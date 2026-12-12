# Remove example-specific special cases and test-harness leakage

## Goal and execution contract

Eliminate example-driven special cases, ad-hoc patches, brittle GHC-internal
workarounds, and test-harness leakage from `src/`. Replace them with clean,
general translation rules verified through strict public-seam TDD.

All architectural and scope choices are settled in this specification. Implement
it phase by phase, regenerate the examples, validate each phase, and repeat
independent full-branch reviews until the final tested commit passes both Spec
and Standards review with no unresolved actionable findings.

Use established software-engineering practice and evidence from the
implementation, tests, and small compiled experiments to settle remaining
implementation details. Prefer the simplest general solution that satisfies the
requirements. If an unexpected blocker or genuine ambiguity arises that evidence
cannot settle, ask the user with competing verified options and a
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

## Settled architectural decisions

1. **Test-harness boundary (Phase 1):** Remove all test-only attestation and
   fixture staging (`AcceptedOptions.hs`, `AcceptedSource.hs`, `Publication`,
   `stageAndTranslate` / `"Example.hs"`, `verifyOrigin`, `publicationSyntax`)
   from `src/` completely, and sever `test-suite cost-translate-test` from
   `cost-translate:translator-internal`.
2. **Built-in library & container boundary (ADR 0003 — kept as-is for now):**
   Retain the documented ADR 0003 higher-order `Prelude` library boundary
   (`head`, `tail`, `filter`, `map`, `zipWith` -> `Memorist.Example.List`;
   `Data.Foldable.{foldr, foldl, concatMap}` -> `FoldableT`; `[]`, `Maybe`,
   boxed 2-tuples `(,)`, scalars, 16 binary scalar operators, unary `NegApp`,
   and `(.)`). Do **not** expand scope to general higher-order function
   translation or N-tuples (`n >= 3`) in this work. Apply Phase 2's cleanups
   around this boundary: remove dead `Resolve.hs` entries, match all built-ins
   by resolved GHC identity (ADR 0002), emit support blocks only on demand, and
   replace single-name collision hacks with general name hygiene.
3. **Local value sharing (Option 4A — monomorphic `M.lazy` only):**
   Support monomorphic local value sharing (`let x = e` -> `x <- M.lazy (emit
   e)`), including locals whose types reference outer in-scope type variables.
   Cleanly reject locally polymorphic or constrained zero-arity local value
   bindings (`not (null vars) || not (null predicates)`) with a source-located
   diagnostic. Delete all of `src/Cost/Translate/Sharing/*`,
   `src/Cost/Translate/Specialize/*`, and
   `src/Cost/Translate/Frontend/Polymorphic.hs`.
4. **Layout & readability heuristics (Option 5B — delete brittle hacks, keep
   clean readability passes):** Delete `matchInlineableShortBind`,
   `Evidence.hs`'s GHC-internal Core-wrapper/unit certification, `Strict.hs`'s
   Core WHNF heuristic, the hardcoded `exhaustive` string table, and
   `withMatchThunk`'s fragile `scopedAnnotation` heuristic. Keep clean, general
   readability passes (`Fallback.hs`, `soleRoute` backed by `TyCon`-derived
   exhaustiveness, simple closed-scalar force reuse without Core-wrapper
   matching, and applicative constructor emission) so existing `examples/*M.hs`
   remain compact and readable. Shift tests from exact-AST assertions to
   behavioral assertions.

## Required TDD and anti-special-case discipline

Follow the `tdd` skill on every slice, with five rules designed to prevent new
special cases from creeping back in:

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
     `DemandK`, `GeneratedK`, `ShapeK`, `List`, `Maybe`, `Pair`, plus fresh
     identifiers), not just `Foldable`.
   - Types and constraints: test multiple unrelated classes and scalar types
     (`Num Double`, `Fractional Float`, `Eq Char`, `Ord Bool`, user ADTs), not
     just `Num Int`/`Num Integer`.
   - Arity, expressions, and module names: test multiple arities (0, 1, 2, 3),
     non-trivial subexpressions (`n + 1`, `work n`, `error msg`), and
     non-`Example` module/file names.
   - Diagnostic boundaries: test that locally polymorphic and constrained
     zero-arity `let`/`where` bindings across multiple types/classes/arities are
     rejected cleanly with source-located diagnostics, while monomorphic locals
     referencing outer type variables still succeed and share one thunk.
3. **Add grammar-based / property-based differential tests.** Add a QuickCheck
   generator (in `test/`) for small pure Haskell modules in the supported
   subset (random module names, ADTs, monomorphic `let`/`where`, guards,
   `case`, calls) that verifies through `translateFile`:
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
     (`intTy || integerTy`), or new hardcoded example hacks.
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

### Phase 1: Remove test-only attestation and fixture staging from `src/`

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

### Phase 2: Eliminate single-example patches, dead entries, unconditional boilerplate, and inconsistent identity matching

#### 2.1 General name hygiene (remove `"Foldable"` patch and ad-hoc hiding lists)

- Remove the single-name collision hack in `src/Cost/Translate/Names.hs:12`:
  `"Foldable" | suffix == "T" -> "FoldableRepresentation"`.
- Replace it with a general collision-avoidance mechanism covering *all*
  generated support/runtime type, class, constructor, and value names (`Scalar`,
  `FoldableT`, `GeneratedDemand`, `RepOf`, `DemOf`, `ReprK`, `DemandK`,
  `GeneratedK`, `ShapeK`, etc.) so user datatypes and bindings named after *any*
  support symbol compile cleanly.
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
- Consolidate scattered, incompatible built-in identification into one central
  registry module that matches by resolved GHC identity (`Name`, `TyCon`,
  `Module` / wired-in constants), preserving the ADR 0003 supported-library
  boundary while eliminating:
  - Unqualified occurrence-string matching in:
    - `src/Cost/Translate/Frontend/Signatures.hs:78-90` (11 typeclasses).
    - `src/Cost/Translate/Datatypes/Types.hs:50,74` (6 primitive types).
    - `src/Cost/Translate/Kinds.hs:65-68` (6 built-in kinds).
    - `src/Cost/Translate/Frontend/Prepare.hs:166` (4 numeric literal types).
  - `"GHC."` module-name prefix matching in `src/Cost/Translate/Validation.hs:92-97`.
  - Duplicated scalar/container/class tables across `Validation.hs`,
    `Datatypes/Types.hs`, `Datatypes/DemandSupport.hs`, and
    `Frontend/Signatures.hs`.
  - The assumption in `src/Cost/Translate/Datatypes/Types.hs:69` (`promotedName`)
    that every non-local promoted constructor lives in `Prelude.` (qualify from
    the defining module or restrict cleanly by resolved identity).

#### 2.3 On-demand support emission (no unconditional boilerplate or orphan `Char` spam)

- Stop unconditionally emitting `scalarSupport`, `foldableSupport`,
  `charSupport`, `generationSupport`, and `builtinDemandSupport` into every
  generated module (`src/Cost/Translate/Frontend/Sections.hs:38-41`,
  `src/Cost/Translate/Datatypes/Assembly.hs:37-46`).
- Emit each support block only when actually referenced by the generated
  module's datatypes or translated bindings:
  - `Scalar` only when `Scalar` appears in generated signatures.
  - `FoldableT` (and `import qualified Memorist.Example.List as ML`) only when
    `FoldableT` / `foldrT` / `foldlT` / `concatMapT` or `ML.*` is actually used.
  - `GeneratedDemand` (`DemandSupport` + `BuiltinDemand`) only when the source
    module declares `data` types (or references `GeneratedDemand`).
  - Orphan `Char` instances (`src/Cost/Translate/Datatypes/CharSupport.hs`) only
    when `Char` appears in generated datatype conversions/demands (so
    non-`Char` generated modules can be loaded together cleanly in GHCi).
- Verify that `examples/BasicM.hs` shrinks to just its translated bindings
  without unused `FoldableT`, `GeneratedDemand`, `ML`, `L`, `QC`, or orphan
  `Char` instances.

#### 2.4 Uniform `error` and `undefined` handling

- Replace the literal-`HsString`-only special case for `error` in
  `src/Cost/Translate/Frontend/Emit.hs:301-303` and the separate hardcoded
  `undefined` in `src/Cost/Translate/Frontend/Expression/Thunks.hs:76` with
  uniform handling:
  - `error msg` works for any `[Char]` expression (forcing the `L.ListT Char`
    argument and passing `M.abstract` to `error`, or handling literal strings
    as a direct case without rejecting non-literal `error msg`). Verify against
    `test/GeneratedConstruction.hs` first: if `GeneratedConstruction` forbids
    `M.abstract` in ordinary bodies, confirm whether `error` should support
    string-literal / non-literal arguments via a small audited helper or keep
    an explicit, clear diagnostic message explaining the limit.
  - `undefined` resolves cleanly through the built-in registry instead of an
    ad-hoc branch in `Thunks.hs`.

---

### Phase 3: Remove polymorphic/constrained local value sharing and helper specialization (Option 4A)

Implement Option 4A: **monomorphic `M.lazy` local sharing only**, cleanly
rejecting locally polymorphic and constrained zero-arity local value bindings.

#### 3.1 Delete special-case modules in `src/`

Remove all 18 modules (and remove them from `cost-translate.cabal`):
- `src/Cost/Translate/Sharing.hs` and all 13 modules in
  `src/Cost/Translate/Sharing/`:
  `Keys.hs`, `Native.hs`, `NativeSupport.hs`, `Paths.hs`, `Producer.hs`,
  `Projection.hs`, `Reflected.hs`, `ReflectionTypes.hs`, `Residual.hs`,
  `Schema.hs`, `Specialization.hs`, `Structural.hs`, `Support.hs`.
- `src/Cost/Translate/Specialize.hs` and both modules in
  `src/Cost/Translate/Specialize/`: `Analysis.hs`, `Selection.hs`.
- `src/Cost/Translate/Frontend/Polymorphic.hs`.

#### 3.2 Simplify local value lowering and surrounding modules in `src/`

- **Uniform local value rule (`Frontend/Emit.hs`, `Frontend/LocalValues.hs`):**
  - For every zero-arity local `FunBind` (`let x = e` / `where x = e`):
    - Inspect its inferred type `ty` via `tcSplitSigmaTy ty` (yielding
      `(vars, predicates, _)`).
    - If `not (null vars) || not (null predicates)`, fail with a clear
      source-located diagnostic (e.g., `"polymorphic or constrained local value
      bindings are unsupported"`).
    - Otherwise (including monomorphic bindings whose types mention *outer*
      in-scope type variables, such as `foo :: a -> (a, a); foo x = let y =
      keep x in (y, y)`), lower uniformly to `x <- M.lazy (emit e)` (plus
      `M.force` + `Prelude.seq` if syntactically strict `let !x = e`).
    - Check whether any existing non-polymorphic fixture writes an unannotated
      `let x = []` that GHC generalizes to `forall a. [a]` even when used at
      one concrete type; inspect actual `inferredBindings` and handle cleanly
      without reintroducing ad-hoc heuristics.
- **Clean up dead plumbing across `src/`:**
  - `Frontend/Emit.hs`: replace the 7-way cascade (`nativeAlias`,
    `constructorPayload`, `plannedSpecializations`, `phantomAllocation`,
    `allocateShared`, `sharedAt`, `sharedAtBy`) with the single monomorphic
    `M.lazy` path.
  - `Frontend/LocalValues.hs`: delete `allocateSpecialized`,
    `specializedAllocations`, `allocateSpecialization`, `specializedAllocation`,
    `nativeAlias`, `allocateShared`, `sharedAllocation`, `bodyTypeRenamings`,
    and factory-signature special-casing.
  - `Frontend/Environment.hs` & `Frontend/Resolve.hs`: delete
    `SpecializedThunks`, `resolveAt`, `reflectiveBindings`, `producerCalls`,
    and `scopedTypeVariables` if unused.
  - `Frontend/Module.hs` & `Frontend/ModulePlan.hs`: delete `specializeHelpers`,
    `planProducers`, `emitProducer`, `specializedLocals`, `allocationScopes`,
    `reflectedLocals`, and `workerNames`.
  - `Frontend/NamePlan.hs` & `Frontend/Allocation.hs`: delete
    `plannedSpecializations`, `plannedNativeSchemas`, `plannedAnchors`,
    `plannedBodies`, and `assignSpecializations` (use the binding's local name
    directly for `x <- M.lazy (...)` instead of redundant `yanchor <- M.lazy
    ...; let y = yanchor`!).
  - `Frontend/Sections.hs` & `Pretty.hs`: delete `sharingSupport`,
    `nativeSharingSupport`, `nativeSchemaSupport`, `LiberalTypeSynonyms`,
    `ImpredicativeTypes`, `TypeApplications`, `reflectionExtensions`, and
    unused imports (`Reflection`, `NE`, `Char`, `Void`) that were only used by
    reflected/native sharing.
  - `Frontend/Signatures.hs`: delete `reflected` / `Reflection.Typeable` and
    `factory` (`() -> ...`) parameters.
  - `Typed.hs`: delete `FunctionType`, `AllocationScope`, `functionTypes`,
    `extendAllocationScope`, `nameableType`, `nameableDeclaredGivens`,
    `functionGivens`, `wrapperEvidence`, `checkedPredicates`,
    `lexicalAbstractions`, `wrapperVariables` (retaining only expression type
    recovery and `hasFreshAnnotationVariables` as still needed).

#### 3.3 Update tests, examples, and documentation for Option 4A

- Update `test/Main.hs`, `cost-translate.cabal`, and `test/`:
  - Remove `ProducerSharing` (`test/ProducerSharing.hs`) and
    `CapturedKeySharing` (`test/CapturedKeySharing.hs` +
    `test/captured-key-controls/`).
  - Remove or convert the polymorphic/constrained local-value sharing reference
    fixtures in `test/cases/` (and remove obsolete entries from
    `test/ReferenceSelection.hs`'s `knownFailures` catalog). Add focused
    diagnostic tests verifying that polymorphic and constrained local value
    bindings across multiple classes/types/arities are rejected cleanly with
    source locations, while monomorphic locals capturing outer type variables
    (`examples/ThunkArguments.hs:53`, etc.) pass with full sharing.
  - Update `examples/ThunkMatching.hs` (remove `localDictionaries` and
    `localPolymorphic` or move them to negative diagnostic tests; note
    top-level `shared` / `sharedEmpty` remain valid top-level monadic value
    actions).
  - Check `examples/ScopedAnnotations.hs` (`caseFactory` / `guardFactory` use
    top-level `shared`, not local polymorphic values — verify they stay valid).
  - Remove obsolete `RuntimePolymorphicSharingGate` references if no longer
    relevant, or check whether `test/ReferencePolicy.hs` expects it.
- Update `docs/adr/0004-explicit-thunks-and-limited-function-translation.md`,
  `README.md`, `CONTEXT.md`, and `examples/README.md` to document monomorphic
  local sharing directly as current behavior.

---

### Phase 4: Strip brittle layout and GHC-internal heuristics while preserving clean example readability (Option 5B)

Remove the genuinely brittle hacks while keeping clean, general readability
passes so `examples/*M.hs` stay readable (expecting only 1 line to change in
`examples/BatchedLazyM.hs:451` from dropping `matchInlineableShortBind`, beyond
Phase 2's boilerplate reduction and Phase 3's cleaner `y <- M.lazy ...` local
binds).

#### 4.1 Delete `matchInlineableShortBind`

- Delete `matchInlineableShortBind` from
  `src/Cost/Translate/Frontend/Expression/Arguments.hs:99-125` (the post-hoc
  `GhcPs` AST rewriter for 2-statement `do { x <- M.lazy e; f ... x }`).
- `classify` in `Arguments.hs:94-97` checks `blockFree` directly.
- Update `test/ConstructorLayoutChecks.hs` and `test/PaperScalarChecks.hs` to
  assert observable values, ticks, partial demands, and allocation scopes
  instead of requiring `>>=` short-bind rewriting.

#### 4.2 Remove GHC-internal wrapper certification in `Evidence.hs`

- Replace `src/Cost/Translate/Frontend/Expression/Evidence.hs`'s 150 lines of
  brittle GHC-internal matching (`literalType` matching `OverLitTc False` +
  `HsWrap (WpCompose (WpEvApp (EvExpr (Core.Var d))) (WpTyApp actual))` +
  `floatDataCon`/`doubleDataCon`, `knownDictionary` whitelisting
  `[primUnit, ghcInternalUnit, bignumUnit]`, `dictionaryAliases`) with direct
  type-based closed-scalar checks using `occurrenceTypes` and `closedScalar`
  (sound because `Frontend/Gates.hs` rejects user typeclasses/instances and
  `Validation.hs` validates scalar comparisons).
- Keep clean, general closed-scalar force reuse in `Values.hs`/`Scalar.hs`/
  `Conditions.hs` and short-circuit `&&`/`||` so `BasicM`, `InsertionSortM`,
  `MergeSortM`, `NewtonRaphsonM`, `ListPatternMatchingM`, and `BatchedLazyM`
  retain clean `if 0 < nValue` / `pure (xValue + xValue)` output without
  allocating zero-cost literal thunks for closed scalars.
- Remove any dead literal-type duplication (`Frontend/Prepare.hs:156-170` if
  superseded by `occurrenceTypes` / the unified built-in registry).

#### 4.3 Delete `Frontend/Strict.hs` (Core `exprIsHNF` / `WpEvLam` heuristic)

- Delete `src/Cost/Translate/Frontend/Strict.hs` (and remove it from
  `cost-translate.cabal`).
- Simplify `Frontend/LocalValues.hs`, `Frontend/Prune.hs`, and
  `Frontend/Prepare.hs`:
  - Keep syntactic strict-binding detection (`SrcStrict` on `FunBind`) as a
    tiny helper in `Frontend/Syntax.hs`.
  - Lower every strict local `let !x = e` uniformly via `x <- M.lazy (emit e);
    v <- M.force x; Prelude.seq v ...` (forcing a WHNF thunk does 0 ticks and
    never diverges, so value and cost semantics are unchanged).
  - Keep `Frontend/Prune.hs` for unused lazy local bindings only (never pruning
    strict `let !x = e`), without running GHC Core `exprIsHNF` or inspecting
    `WpEvLam` wrappers.

#### 4.4 Replace hardcoded `exhaustive` constructor table with `TyCon`-derived exhaustiveness

- Delete the hardcoded constructor-family table in
  `src/Cost/Translate/Frontend/Patterns.hs:221-235` (`[["L.NilT","L.ConsT"],
  ["M.NothingT","M.JustT"], ["False","True"]]`) and the hardcoded `"M.PairT"`
  seed in `src/Cost/Translate/Frontend/ModulePlan.hs:74`.
- Derive both `singleConstructors` and constructor-family exhaustiveness
  uniformly from GHC's `TyCon` (`tyConDataCons`) for source datatypes and the
  central built-in registry's runtime `TyCon`s (`listTyCon`, `maybeTyCon`,
  `tupleTyCon Boxed 2`, `boolTyCon`, `unitTyCon`).
- Keep `soleRoute` and `Fallback.hs` backed by this general `TyCon`-derived
  exhaustiveness so `InsertionSortM`, `MergeSortM`, `ListPatternMatchingM`,
  `BatchedLazyM`, and `ConstructorEquationsM` stay clean and flat.

#### 4.5 Replace `withMatchThunk`'s fragile `scopedAnnotation` heuristic

- Remove `scopedAnnotation` (`src/Cost/Translate/Frontend/Expression/Thunks.hs:119-133`)
  and its special-case branch in `src/Cost/Translate/Frontend/Emit.hs:323-327`.
- Replace it with a clean, general rule: whenever a `case` or pattern-guard
  scrutinee carries an explicit type signature (`ExprWithTySig`), bind its
  thunk in a `let` (or preserve its outer type without re-emitting inner
  shadowable annotations), ensuring `examples/ScopedAnnotations.hs` and
  arbitrary shadowed `forall` scopes typecheck without fragile `RdrName`
  scanning.

#### 4.6 Add grammar-based QuickCheck differential tests

- Add a dedicated test module in `test/` (registered in `test/Main.hs`) that
  generates random small pure Haskell modules in the supported subset (random
  module names, ADTs, monomorphic `let`/`where`, guards, `case`, calls,
  primitives), translates them through `Cost.Translate.translateFile`, compiles
  them against `MemoristANT`, and checks value equivalence, entry ticks,
  partial-demand laziness, and local thunk sharing.
- Ensure `test/ConstructorLayoutChecks.hs`, `test/PaperScalarChecks.hs`, and
  `test/ConditionChecks.hs` verify behavioral guarantees (values, costs,
  sharing, force counts where semantically meaningful) without brittle
  implementation-coupled AST patterns.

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
just counts), and report baseline failures separately from intentional Phase 3
scope removals or regressions.

Commit each coherent phase cleanly. Before final review, pin the committed
candidate `HEAD`, run the full validation suite on that exact commit, confirm
`make -C examples` leaves a clean working tree, and retain command logs.

## Review, fix, and repeat

Use the `code-review` skill's pinned-artifact workflow. Supply this file as the
Spec and repository instructions (`AGENTS.md`, `CONTEXT.md`, `docs/adr/`,
`docs/source-policy.md`) as Standards. Delegate two fresh, independent reviewers
for every round covering the full fixed `BASE..HEAD` range:

- **Spec reviewer:** verifies all four phases are complete, no test-only
  attestation/staging or `"Example.hs"` remains in `src/`, `test/` depends only
  on the public `Cost.Translate` seam, built-ins match by resolved GHC
  identity, support blocks emit on demand, all 18 polymorphic-sharing /
  helper-specialization modules are removed with clean diagnostics, Option 5B
  cleanups preserve example readability, and triangulated + property-based
  behavioral tests cover every surviving rule.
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
- Phase 2 is complete (general name hygiene replaces `"Foldable"`, dead
  `Resolve.hs` entries removed, one resolved-identity built-in registry,
  on-demand support emission, uniform `error`/`undefined`).
- Phase 3 is complete (Option 4A: all 18 `Sharing/*`, `Specialize/*`, and
  `Polymorphic.hs` modules deleted; monomorphic `M.lazy` local sharing; clean
  diagnostics for polymorphic/constrained local value bindings; docs/tests
  updated).
- Phase 4 is complete (Option 5B: `matchInlineableShortBind`, `Evidence.hs`
  Core-wrapper checks, `Strict.hs`, hardcoded `exhaustive` table, and fragile
  `scopedAnnotation` heuristic removed; clean readability preserved across
  `examples/*M.hs`; triangulated and property-based differential tests added).
- Examples are regenerated with a clean working tree; `validate.sh`,
  `stack-test.sh`, known-failure comparison, and `cost-translate-integration`
  all pass.
- Both final full-range reviews pass on the exact validated `HEAD` with no
  unresolved actionable findings.

Report the branch, fixed `BASE`, final `HEAD`, validation results,
baseline/known-failure comparison, both review verdicts, and log/report
locations.
