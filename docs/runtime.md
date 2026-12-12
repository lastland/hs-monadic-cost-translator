# External Memorist runtime

Git pins [`hs-pbt/`](../hs-pbt) to upstream commit
[`7ef48856`](https://github.com/hzelkatz/memorist-hs-pbt/commit/7ef48856777ad0165b3bcdcfb0a49c22288390e5).
The submodule tracks `main` for updates. The translator package does not depend on
`MemoristANT` at build time.

## Setup and build

From the translator repository root, sync the `hs-pbt/` submodule URL from
`.gitmodules`, initialize the
submodule, and build the runtime library:

```sh
git submodule sync -- hs-pbt
git submodule update --init -- hs-pbt
stack build MemoristANT:lib
```

The reference suite checks the source fingerprints of eight runtime modules
against the constants in [`test/ConstructionRuntime.hs`](../test/ConstructionRuntime.hs).
When updating the pin, review the changes to those modules before accepting new
fingerprints from the rebuilt GHC interfaces (`ghc --show-iface`, `src_hash`).

Rebuild `MemoristANT:lib` after editing or updating the external runtime. A test
invocation targeting only `cost-translate` can otherwise use the previously
registered runtime, because the translator deliberately has no runtime build
dependency.

## Interface

`Memorist.Memorist` is the public ANT runtime facade. `MemoristANT.cabal` hides
the internal modules (`Memorist.Base.*`, `Memorist.Data.Interface`,
`Memorist.Data.Interface.*`, and `Memorist.Infer.Infer`) and does not expose
`Memorist.Base.Strict`. The public `MemoristT` is abstract: clients can observe
it with `runMT`, but cannot use record update or `MonadState` to rewind a live
allocator. The `Memorist` class uses `m -> s` to infer the state type for
observers such as `eval1`.

ANT keeps `genName` and `enclose` private. `lazy` allocates a named thunk;
forcing that thunk more than once in one computation counts its work once.
Observers can still run separate computations, and the public thunk constructors
let clients construct their own metadata.

## Check the contract

The [reference and integration commands](source-policy.md#regressions-and-ci)
verify the submodule pin and build the runtime. For focused runtime checks:

```sh
sh scripts/stack-test.sh cost-translate:test:cost-translate-test --test-arguments="runtime-allocator generated-construction" --ghc-options='-Wall -Werror'
"$(python3 test/source_policy.py print-hlint)" hs-pbt/src/Memorist/Base/Core.hs hs-pbt/src/Memorist/Base/ANT.hs
```

The client-compilation checks expose `mtl` explicitly. Rejection must come from
the absent capability or private representation, not from a hidden package.
The controls execute ordinary lazy and strict `State` computations and check ANT
thunk allocation and sharing at `-O0` and `-O2`. Both `stack.yaml` and
`integration/stack.yaml` set `apply-ghc-options: targets` so `--ghc-options='-Wall -Werror'`
applies only to the selected test targets while leaving external `hs-pbt/` warnings visible.
Generated-output warning checks retain their separately documented scope.
