# Preserve explicit sharing with limited function translation

Represent supported local value bindings with explicit shared thunks and wrap
every ordinary lazy datatype field in a thunk, including primitive-valued
fields. Primitive values have no internal lazy structure, but computing a field
can still diverge or fail. Reusing runtime usage-set accounting only works when
the translator preserves thunk identity across repeated references to the same
source binder rather than reallocating it at each use.

Limit local value sharing to non-recursive monomorphic zero-argument `let` and
`where` bindings, lowered uniformly to one `M.lazy` allocation per source
binding (`x <- M.lazy ...`). Repeated references to one source binder reuse that
thunk, whereas a separate local alias binding allocates its own thunk. Strict
local bindings (`let !x = e`) force their thunk to weak head normal form before
evaluating the continuation. A monomorphic local may mention outer type variables
and use an enclosing function's constraints without introducing fresh local
quantifiers or predicates. Before pruning or emission, a semantic gate walks
GHC's original renamed group and checks each zero-argument local binding against
its raw inferred type from typechecking with `tcSplitSigmaTy`. It
rejects any binding with fresh quantified variables or local predicates—even
when unused, in a dead branch, or unannotated and used at one concrete type—and
fails closed when a binding has no inferred type, reporting a source-located
diagnostic. Keeping local sharing uniformly monomorphic avoids runtime type
views, dictionary-keyed caches, and helper specialization while keeping
generated code simple and preserving ordinary field laziness, source entry
ticks, and named local function captures.

Module-level zero-argument values remain ordinary uncached monadic
actions—including generalized polymorphic or constrained actions—so every source
function stays directly callable without an initializer or environment argument.
Executing those actions again does not retain their earlier results.
Source-global sharing costs and thunk identity are outside the translator's
current scope. The limitation and scope decision are recorded in
[issue #2](https://github.com/lastland/hs-monadic-cost-translator/issues/2#issuecomment-6972277826), with
the identity scope confirmed in
[issue #4](https://github.com/lastland/hs-monadic-cost-translator/issues/4). This
does not change the source cost model or weaken monomorphic local sharing or
local identities.

For function applications, use resolved definitions, inferred types, explicit
parameter counts, supplied argument counts, and supported library conventions.
Log syntactic counts and adaptations. Do not require annotations or arity files:
for this subset they duplicate information already present in the definition.

Support named local and top-level functions (including polymorphic and
constrained positive-arity functions), captured surrounding variables,
composition, and direct partial application at arbitrary supported argument
counts. The binary `curryKM` adapter is a reference pattern, not a two-argument
scope limit. Its generalized use must be validated end to end before generating
it automatically. Reject unsupported aliases and computed function results
rather than infer calling behavior through arbitrary code or accept unchecked
numeric overrides that could move tick boundaries.

This deliberately limits analysis while retaining useful higher-order library
calls. Locally polymorphic or constrained zero-argument value bindings,
recursive value bindings, and anonymous source lambdas remain outside the
supported subset; monomorphic local value bindings and named local functions
capturing values are explicitly supported.
