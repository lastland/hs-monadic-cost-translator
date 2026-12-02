# AnT-preserving applicative constructor emission

## Goal and execution contract

Implement this specification, regenerate the examples, validate the result, and
repeat independent full-branch reviews until the final tested commit passes both
Spec and Standards review with no unresolved actionable findings.

Use established software-engineering practice and evidence from the implementation,
tests, and small compiled experiments to settle implementation details. Prefer the
simplest solution that satisfies the requirements. When the evidence does not settle
a design or scope choice, ask the user with the competing choices, evidence, and
your recommendation. Continue independent work while awaiting that decision.
An unresolved choice or unavailable required check is a blocker, not completion.

This file is the specification for a fresh implementation session; the preceding
conversation and its temporary artifacts are not required.

## Starting point

- Fixed review base (`BASE`): `c7f333d4cf139a2845c50f57bff56c78366d5a8f`.
- That merge commit contains the previous constructor-layout implementation.
  Its Git tree is identical to validated commit
  `839097c7708fb17b8bc3a25791f5d13df903e602`:
  `7f247cc1db311eb4e1d1d2dbe01439f370d6060f`.
- Recorded baseline: validation and example regeneration passed; the default
  Stack suite passed all 150 reference cases and its infrastructure tests.
  The known-failure run reproduced 27 catalogued failures with 193 matching
  diagnostics.

Create a feature branch from clean `main` containing this specification.
Keep the specification commit in the branch. Confirm that `BASE` is an ancestor
and inspect any intervening changes before editing. Keep `BASE` fixed throughout
the review loop; review the entire `BASE..HEAD` range after every fix.

Reuse the recorded baseline passes rather than repeating the unchanged baseline
suite. Optional retained evidence in the original local environment:

- Default passing run: `${TMPDIR%/}/stack-test.QCFsrh`.
- Known-failure run at the validated tree: `${TMPDIR%/}/stack-test.7M5AXy`.
- Earlier comparison baseline: `${TMPDIR%/}/stack-test.iwaNp8`.
- Previous diagnostic-comparison script:
  `${TMPDIR%/}/opencode/ant-review.gEdcvI/compare_known.py`.

The recorded counts identify the baseline, but counts alone do not establish
failure parity. Reuse retained baseline evidence when available. If the logs
needed for comparison are unavailable, reproduce the known-failure evidence in an
isolated checkout of `BASE`. If intervening implementation changes affect the
baseline or task scope, resolve that discrepancy before proceeding.

## Required generated form

Replace bindings that only assemble a constructor with direct applicative
expressions. For example:

```haskell
let build1 = do
      arg2 <- M.lazy compute0
      pure (M.PairT x arg2)
arg0' <- M.lazy build1
```

becomes:

```haskell
arg0' <- M.lazy (M.PairT x <$> M.lazy compute0)
```

For multiple independently prepared fields:

```haskell
arg0' <- M.lazy $
  M.PairT <$> M.lazy actionA <*> M.lazy actionB
```

Use these rules consistently for list literals, explicit cons, tuples, records,
and user constructors:

| Field preparation | Rendering |
| --- | --- |
| No fresh allocations | `pure (C x y)` |
| Leading reused fields, then a fresh field | `C x <$> M.lazy action` |
| Multiple fresh fields | `C <$> M.lazy left <*> M.lazy right` |
| A reused field after an effectful operand | Continue with `<*> pure existingThunk` |

Reuse the existing thunk itself, including repeated references such as `[x,x]`.
Keep suspended literals inline. Preserve nullary constructors as `pure C`.
Use `do` when later computations depend on earlier results. Bindings for source
sharing and complex computed actions remain useful; a constructor wrapper alone
does not justify a `buildN` helper.

Inline short computed field actions that only suspend a simple argument and
pass it to a function. In `BatchedLazyM.dequeueM`, the pair's second field
should contain the allocation of `BatchedT front rear` followed by `checkM`,
without a local `compute0` binding. Keep both steps inside that field's
`M.lazy`: allocating the argument alongside the outer pair would advance the
caller even when the pair is never forced. When this single allocation
supplies the final argument, render `allocation >>= function` (or a partially
applied function). Keep `do` for longer dependent clauses.

The maintained `examples/DatatypesM.hs` example should have the following shape,
with generated names and formatting allowed to differ:

```haskell
sampleM :: M.MemoristM Integer
sampleM = do
  arg0 <- M.lazy $
    MoreT <$> M.lazy
      (EndT <$> M.lazy
        (L.ConsT <$> M.lazy (pure (7 :: Integer))
          <*> M.lazy
            (L.ConsT <$> M.lazy (pure (8 :: Integer))
              <*> M.lazy
                (L.ConsT <$> M.lazy (pure (9 :: Integer))
                  <*> M.lazy (pure L.NilT)))))
  readNestedM arg0
```

This form was checked in GHCi against both the current implementation and an
independent full-run expectation from zero and a nested nonzero starting name.
The implementation must establish the same properties through maintained tests.

## Preservation requirements

1. Preserve every `M.lazy` allocation's parent and sibling order. Memorist's
   applicative instance sequences left to right; each operand must remain in the
   same enclosing allocation scope.
2. Preserve thunk identity, reuse, laziness, ticks, forces, usage paths, and the
   caller's next fresh name. Compare full observations, not just returned values.
3. Keep prerequisite allocations at their existing level and sequence position.
   In `computedFieldM`, for example, the literal argument to `tagged` belongs to
   the constructor's caller, while the sum argument belongs to the delayed call.
   A field-preparation `do` may be an applicative operand if it preserves these
   boundaries. Use dependent sequencing when fields cannot be composed independently.
4. Preserve lexical and type scope, including explicit `forall` annotations,
   dictionary evidence, lambda-bound variables, and scalar values established by
   earlier forces. Use the existing Name Plan for any generated binders.
5. Preserve the existing resolved field order for records, including records
   written in a different source order. Preserve missing-field failure behavior.

Moving an allocation outside its enclosing `M.lazy` is not this transformation.
Starting from name `[0]`, the original pair example allocates the pair at `[0]`,
its fresh field at `[0,0]`, and leaves caller name `[1]`. Allocating the field
first in the caller instead gives field `[0]`, pair `[1]`, and caller name `[2]`.
The latter changes AnT behavior even if the returned pair looks identical.

## Implementation sequence

### 1. Inspect and reuse the current implementation

Read repository instructions, `CONTEXT.md`, relevant ADRs under `docs/adr/`, and
`docs/source-policy.md`. Inspect the code and tests as the authority for behavior.

Start with:

- `src/Cost/Translate/Frontend/Expression/Constructors.hs`: constructor assembly,
  action collection, suspension, and scope boundaries.
- `src/Cost/Translate/Frontend/Expression/Arguments.hs`: field prerequisites,
  thunk preparation, and ordinary calls.
- `src/Cost/Translate/Frontend/Expression/Thunks.hs`: suspension and constructor
  return helpers.
- `src/Cost/Translate/Frontend/Expression/Values.hs`: scalar scope propagation
  and right-operand isolation after new scalar bindings.
- `src/Cost/Translate/Datatypes/Constructor.hs`: the existing `applicative`
  renderer, already used by datatype conversions and demand generation.
- `src/Cost/Translate/Output/Expressions.hs`: structural AST construction and
  operator precedence.

Share the existing applicative renderer through suitable output utilities rather
than adding a second implementation. Support partially applied constructors for
leading reused fields. Compose field preparations before introducing disposable
argument bindings; retain explicit sequencing for genuine dependencies.

Remove constructor-only helper emission and its unused Name Plan entries.
Inspect `src/Cost/Translate/Frontend/Expression/ConstructorSites.hs`,
`src/Cost/Translate/Frontend/NamePlan.hs`, and
`src/Cost/Translate/Frontend/Syntax.hs` for affected callers. Retain machinery
still needed by computed actions and their scope boundaries. Make cleanup
proportional to this change.

After each coherent change, compile and run affected behavioral tests before
continuing. Completion of this step requires generated candidates that parse,
typecheck, and implement the required forms through the normal translation path.

### 2. Update readability checks without weakening semantic checks

Update `test/ConstructorLayoutChecks.hs` and the relevant views in
`test/GeneratedSyntax.hs`. Current checks require named actions and reject nested
allocations inside expressions; those assumptions conflict with this specification.
Replace them with structural assertions that:

- Pure constructor trees, including `sampleM`, shallow/deep trees, and long lists,
  use applicative construction without local construction helpers.
- Constructor assembly does not add a `do` or `let` block per constructor level.
  Nested applicative expressions and their necessary parentheses are expected.
- Literals remain inline and reused fields introduce no additional allocations.
- Dependent computations and type annotations remain in their required scopes.
- Alternating constructor/call, negation, and scalar-wrapper cases retain bounded
  administrative block/helper nesting through appropriate computed-action naming.

Adapt `test/PaperScalarChecks.hs` and any other affected consumers of generated
syntax to follow applicative operands. Continue checking scalar force counts,
allocation boundaries, scoped annotations, and closure behavior. Inspect
`test/CapturedKeySharing.hs` so an assertion cannot silently miss an allocation
because its syntax changed.

Test structure and behavior rather than whitespace or particular temporary names.
Demonstrate that the new checks reject representative incorrect output, including
unnecessary constructor helpers or incorrect allocation placement.

### 3. Establish semantic equivalence

Keep the existing independent handwritten references and their expected
observations. Extend fixtures and references only where coverage is missing:

- `test/cases/constructor-action-layout/{Example,Reference,Case}.hs`;
- `examples/checks/DatatypesSample.hs` for the maintained non-regular datatype
  example, separately from the regular datatype used by the reference fixture.

Cover unary and multi-field constructors, mixed fresh/reused fields in different
positions, `[x,x]`, records with reordered source fields, sibling allocation order,
skipped and demanded failing fields, prerequisites, and lexical/type boundaries.
Use asymmetric field computations so allocation reversal is observable.

Check `sampleM` with full `M.runM` observations from both starting names: value 7,
one tick, the same four zero-cost usage paths, and one caller-name advance.
The existing check derives the paths by taking four successive `M.nshift` names
from the start and expects `M.nnext start` as the final name.

Add focused negative controls for moving a child allocation outward, reversing
allocation order, and reallocating a reused thunk. References must remain
independent of generated output. Complete this step when the affected reference,
scope, sharing, and negative-control checks pass.

### 4. Regenerate, validate, and commit

Use the repository scripts and pinned tools:

```sh
sh scripts/format-source.sh CHANGED_SRC_FILES...
sh scripts/check-source.sh
sh scripts/check-hlint.sh
make -C examples
sh scripts/validate.sh
sh scripts/stack-test.sh
sh scripts/stack-test.sh --test-arguments="--known-failures"
```

`CHANGED_SRC_FILES...` is a placeholder for the actual edited `src/` paths.
Select pinned tools according to `docs/source-policy.md`; the earlier environment
needed `PATH="$HOME/.local/bin:$PATH"` to select the pinned HLint.
Run `sh scripts/check-shell.sh` if shell files change.

Run Stack builds and tests sequentially: overlapping builds can invalidate package
IDs used by an in-flight suite. Await background completion before starting another.

Inspect regenerated example diffs and update the human-facing description in
`examples/README.md` to explain the applicative form. Compare known failures
case-by-case and compare normalized diagnostics with the baseline. Normalize only
incidental output such as temporary paths and compiler-generated type-variable
suffixes; preserve semantic values, thunk names, costs, and diagnostic distinctions.
That command normally exits nonzero while catalogued failures remain; matching
counts alone are insufficient. Investigate changed or recovered failures and
report baseline failures separately from regressions.

Commit coherent changes. Before the final review, pin the committed candidate HEAD,
run the full required validation on that commit, and confirm that regeneration
leaves a clean working tree. Record that exact commit and retain the command logs.
If a check requires another edit, commit the fix and validate the new candidate.

### 5. Review, fix, and repeat

Use the `code-review` skill's pinned-artifact workflow. Supply this file as the
Spec and applicable repository instructions as Standards. Explicitly delegate
two fresh, independent reviewers for every round:

- **Spec:** generated forms, AnT ancestry and sibling order, sharing, demand,
  full observations, scope preservation, and readability acceptance criteria.
- **Standards:** repository conventions, module boundaries, reuse, naming,
  unnecessary complexity or dead code, and test quality.

Each reviewer must cover the entire fixed `BASE..HEAD` diff, including regenerated
examples, tests, and documentation. Prepare the workflow's complete artifacts and
verify both reports mechanically. Unread files, incomplete coverage, missing
reviewers, and unverified reports do not constitute a passing review.

Keep a finding ledger outside READMEs. Fix confirmed actionable findings, run
affected checks, commit, and repeat the full-range review with fresh reviewers.
Record evidence for any finding judged inapplicable; obtain reviewer agreement or
ask the user if it remains disputed. Track earlier findings to closure instead of
considering only findings from the latest round.

Revalidate the final commit after fixes. A subsequent change to the reviewed tree
requires another review round and the checks affected by that change.

## Completion

Finish only when all of the following hold:

- The required applicative forms and preservation requirements are implemented.
- Examples are regenerated, required validation passes, and known-failure parity
  is established or any difference is explicitly resolved.
- Both final full-range reviews pass with no new actionable findings, and every
  earlier finding has an evidenced resolution.
- The reviewed and validated HEAD is the same commit, with a clean working tree.

The final response must identify the branch, fixed base, final commit, validation
results, baseline failures, both review verdicts, and the locations of supporting
logs/reports. If only the user can unblock a decision or check, state the blocker
and ask for that input rather than claiming completion.
