# Reference-Policy Specimens

This directory contains small Haskell and Cabal inputs for the static
reference-policy checker ([`test/ReferencePolicy.hs`](../ReferencePolicy.hs)).
Many inputs are deliberately invalid: they include parse errors, forbidden
imports, compiler hooks, disconnected probes, malformed fixture trees, and extra
Cabal test suites. The checker parses and inspects these files directly without
compiling or executing them.

Policy checks validate static structure before semantic tests run: fixture
layout, allowed imports, compiler hooks, static `probes` lists, reachability
into `Generated`, and Cabal suite registrations. They do not verify semantic
correctness, type safety, or authorship. Actual value and cost comparisons live
in [`test/cases/`](../cases/) and run through
[`test/ReferenceRunner.hs`](../ReferenceRunner.hs),
[`test/reference/Observe.hs`](../reference/Observe.hs), and
[`test/reference/Compare.hs`](../reference/Compare.hs).

## Running the Check

Run the `fixture-policy` selector ([`test/Main.hs`](../Main.hs)) from the
repository root via [`scripts/stack-test.sh`](../../scripts/stack-test.sh):

```sh
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="fixture-policy"
```

This command validates [`test/cases/`](../cases/), then runs
[`test/FixturePolicy.hs`](../FixturePolicy.hs) and `checkReferencePolicyTests`.
[`scripts/validate.sh`](../../scripts/validate.sh) also runs `fixture-policy`
without `hs-pbt/`.

## Accepted vs. Rejected Example

Each `Case` module exports `probes :: [Probe]`, a statically known finite list
with unique nonempty labels.

- **Accepted**: [`valid/Case.hs`](valid/Case.hs) (`module Case`) exports only
  `probes` and imports `Generated` and `ReferenceSupport`. It calls
  `Generated.identityM` (defined in [`valid/Reference.hs`](valid/Reference.hs))
  in both costed probes (`scalar` and `demanded`), alongside `snapshot` and
  `failure` probes.
- **Rejected**: [`disconnected/Case.hs`](disconnected/Case.hs) calls `identityM`
  only inside an uncosted `snapshot`. Its costed callback (`scalarSource`) calls
  `Source.double` instead. Every successful costed callback must reach an
  exported `Generated` function, constructor value or record, or `reprM` on an
  exported `Generated` datatype. This specimen therefore fails against the
  fallback [`valid/Reference.hs`](valid/Reference.hs).

Other specimens cover static probe builders
([`valid/CombinatorsCase.hs`](valid/CombinatorsCase.hs)), constructors
([`public-constructor/Case.hs`](public-constructor/Case.hs)), directory
discovery ([`inventory-valid/`](inventory-valid/),
[`inventory-regression/`](inventory-regression/)), and Cabal registrations
([`manifest-valid/fixture.cabal`](manifest-valid/fixture.cabal),
[`registration-nested/`](registration-nested/)). See
[`test/ReferencePolicy.hs`](../ReferencePolicy.hs) for the full rule set.

## Adding and Registering a Specimen

1. Place `.hs` or `.cabal` files in a subdirectory here without symlinks
   ([`cost-translate.cabal`](../../cost-translate.cabal) packages them via
   `data-files`).
2. Register the specimen in [`test/ReferencePolicy.hs`](../ReferencePolicy.hs):
   - `sourceSpecimens`: add `(CaseFile, "dir/Case.hs", expected)` or
     `(ReferenceFile, "dir/Reference.hs", expected)`. A `CaseFile` uses a
     sibling `Reference.hs` if present, or
     [`valid/Reference.hs`](valid/Reference.hs) otherwise.
   - `inventorySpecimens`: add `("inventory-name", expected)` for fixture trees
     checked without Haskell parsing.
   - `manifestSpecimens`: add `("manifest-name/fixture.cabal", expected)` for
     Cabal manifests.
   - Registration specimens: add `("registration-name", expected)` to the inline
     list passed to `expectRegistrations` in `checkReferencePolicyTests`.
3. Set `expected`: `[]` requires zero diagnostics; a nonempty list matches
   required substrings and allows extra diagnostics.
4. Verify with `fixture-policy`.
