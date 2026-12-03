# Reference-Policy Specimens

This directory holds small Haskell and Cabal inputs for the reference-policy
checker ([`test/ReferencePolicy.hs`](../ReferencePolicy.hs)). Some files are
deliberately invalid—containing parse errors, forbidden imports, compiler
hooks, disconnected probes, malformed fixture trees, or extra Cabal test
suites. The checker parses and inspects these files directly without compiling
or running them.

Policy checks validate static structure before semantic tests run: fixture
layout, allowed imports, compiler hooks, static probe lists, reachability into
`Generated`, and Cabal test-suite registrations. They do not establish semantic
correctness, type safety, or handwritten authorship. Real value and cost
comparisons live in [`test/cases/`](../cases/) and run through
[`test/ReferenceRunner.hs`](../ReferenceRunner.hs) with
[`test/reference/Observe.hs`](../reference/Observe.hs) and
[`test/reference/Compare.hs`](../reference/Compare.hs).

## Running the Check

Run the `fixture-policy` selector ([`test/Main.hs`](../Main.hs)) from the
repository root via [`scripts/stack-test.sh`](../../scripts/stack-test.sh):

```sh
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="fixture-policy"
```

It validates [`test/cases/`](../cases/), then runs
[`test/FixturePolicy.hs`](../FixturePolicy.hs) and `checkReferencePolicyTests`.
[`scripts/validate.sh`](../../scripts/validate.sh) also runs `fixture-policy`
without `hs-pbt/`.

## Accepted vs. Rejected Example

Each `Case` module exports `probes :: [Probe]`, a finite list of named
observations determined statically without running callbacks, with unique
nonempty labels:

- **Accepted**: [`valid/Case.hs`](valid/Case.hs) (`module Case`) exports only
  `probes`, while the separate module [`valid/Reference.hs`](valid/Reference.hs)
  (`module Generated`) supplies `Generated.identityM`. `valid/Case.hs` imports
  `Generated` and `ReferenceSupport` and calls `identityM` in both successful
  costed probes (`scalar`, `demanded`), alongside `snapshot` and `failure`
  probes.
- **Rejected**: [`disconnected/Case.hs`](disconnected/Case.hs) calls
  `identityM` only inside a `snapshot`, while its successful costed callback
  (`scalarSource`) calls `Source.double`. Because a `snapshot` records an
  uncosted observation without exercising the computation whose cost is
  compared, this file fails against the fallback
  [`valid/Reference.hs`](valid/Reference.hs): every successful costed callback
  must reach an exported `Generated` function, constructor value/record, or
  `reprM` with an exported `Generated` datatype.

Other specimens cover static probe builders
([`valid/CombinatorsCase.hs`](valid/CombinatorsCase.hs)), constructors
([`public-constructor/Case.hs`](public-constructor/Case.hs)), directory
discovery ([`inventory-valid/`](inventory-valid/),
[`inventory-regression/`](inventory-regression/)), and Cabal registrations
([`manifest-valid/fixture.cabal`](manifest-valid/fixture.cabal),
[`registration-nested/`](registration-nested/)); see
[`test/ReferencePolicy.hs`](../ReferencePolicy.hs) for the full rule set.

## Adding and Registering a Specimen

1. Add `.hs` or `.cabal` files in a subdirectory here without symlinks
   ([`cost-translate.cabal`](../../cost-translate.cabal) packages them via
   `data-files`).
2. Register it in [`test/ReferencePolicy.hs`](../ReferencePolicy.hs):
   - **`sourceSpecimens`**: `(CaseFile, "dir/Case.hs", expected)` or
     `(ReferenceFile, "dir/Reference.hs", expected)`. A `CaseFile` uses a
     sibling `Reference.hs` if present, otherwise
     [`valid/Reference.hs`](valid/Reference.hs).
   - **`inventorySpecimens`**: `("inventory-name", expected)` for fixture trees
     checked without Haskell parsing.
   - **`manifestSpecimens`**: `("manifest-name/fixture.cabal", expected)` for
     Cabal manifests.
   - **Registration specimens**: add `("registration-name", expected)` to the
     separate inline list passed to `expectRegistrations` in
     `checkReferencePolicyTests`.
3. Set `expected`: `[]` requires zero diagnostics; a nonempty list matches
   required diagnostic substrings and permits extra diagnostics.
4. Verify with `fixture-policy`.
