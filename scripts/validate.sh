#!/bin/sh
# Select one installed toolchain for Cabal, Stack, and every child ghc invocation.
set -eu

required_ghc=9.10.3
case $0 in
    */*) script_dir=${0%/*} ;;
    *) script_dir=. ;;
esac
# Keep a sentinel after the path so command substitution preserves final LFs.
root=$(CDPATH='' cd -- "$script_dir/.." && printf '%s/' "$PWD")
root=${root%/}

die() {
    printf 'validate: %s\n' "$*" >&2
    exit 1
}

usage() {
    printf '%s\n' \
        'Usage: sh scripts/validate.sh [reference|integration|--check-compiler|--print-compiler]' \
        'By default, run source, shell, and HLint checks, regressions, and runtime-free tests.' \
        'reference: check example translations and run the Stack reference suite.' \
        'integration: run the Stack integration suites.' \
        'Set HLINT to override HLint discovery for source and reference checks.' \
        'Use installed GHC 9.10.3; no tools are installed by this script.' \
        'Set GHC to a compiler path or command to override discovery.' \
        'Discovery tries ghc-9.10.3, ghc, then Stack (without installing GHC).'
}

case "$#:${1-}" in
    0:|1:reference|1:integration|1:--check-compiler|1:--print-compiler) ;;
    1:--help) usage; exit 0 ;;
    *) usage >&2; exit 1 ;;
esac

# GHCup and other managers often expose versioned symlinks beside a different
# default ghc. Follow the selected link to its installation before setting PATH.
resolve_executable() {
    executable=$1
    while :; do
        directory=$(CDPATH='' cd -P -- "$(dirname -- "$executable")" && pwd) || return 1
        executable="$directory/$(basename -- "$executable")"
        [ -L "$executable" ] || break
        target=$(readlink "$executable") || return 1
        case "$target" in
            /*) executable=$target ;;
            *) executable="$directory/$target" ;;
        esac
    done
    printf '%s\n' "$executable"
}

compiler=
if [ "${GHC+x}" = x ]; then
    compiler=$(command -v "$GHC") || die "GHC is not an executable: $GHC"
else
    for candidate in "ghc-$required_ghc" ghc; do
        candidate=$(command -v "$candidate") || continue
        version=$("$candidate" --numeric-version 2>/dev/null) || continue
        if [ "$version" = "$required_ghc" ]; then
            compiler=$candidate
            break
        fi
    done
    if [ -z "$compiler" ] && command -v stack >/dev/null 2>&1; then
        compiler=$(stack --stack-yaml "$root/scripts/stack-compiler.yaml" --no-install-ghc path --compiler-exe 2>/dev/null) || compiler=
    fi
fi

[ -n "$compiler" ] || die "GHC $required_ghc is required. Install it or set GHC=/path/to/ghc-$required_ghc. No compiler was installed."
[ -x "$compiler" ] || die "compiler is not executable: $compiler"
compiler=$(resolve_executable "$compiler") || die "cannot resolve compiler: $compiler"
[ -x "$compiler" ] || die "compiler is not executable: $compiler"
version=$("$compiler" --numeric-version) || die "cannot query compiler: $compiler"
[ "$version" = "$required_ghc" ] || die "unsupported GHC $version ($compiler); required GHC $required_ghc"

compiler_dir=$(dirname -- "$compiler")
child_ghc="$compiler_dir/ghc"
package_tool="$compiler_dir/ghc-pkg"
[ -x "$child_ghc" ] && [ "$("$child_ghc" --numeric-version)" = "$required_ghc" ] ||
    die "the selected installation must provide ghc $required_ghc in $compiler_dir"
[ -x "$package_tool" ] && [ "$("$package_tool" --version)" = "GHC package manager version $required_ghc" ] ||
    die "the selected installation must provide ghc-pkg $required_ghc in $compiler_dir"

export PATH="$compiler_dir:$PATH"
if [ "${1-}" = --print-compiler ]; then
    printf '%s\n' "$compiler"
    exit 0
fi
printf 'Validating with GHC %s (%s)\n' "$version" "$compiler"
[ "${1-}" != --check-compiler ] || exit 0
export GHC="$compiler"
cd "$root"

if [ "$#" -ne 0 ]; then
    [ "$(git config -f .gitmodules --get-regexp '^submodule\..*\.path$')" = 'submodule.hs-pbt.path hs-pbt' ] ||
        die 'expected hs-pbt/ to be the only submodule in .gitmodules'
    pinned=$(git rev-parse --verify HEAD:hs-pbt) || die 'missing hs-pbt revision in HEAD'
    [ "$(git -C hs-pbt rev-parse --verify HEAD)" = "$pinned" ] ||
        die 'run git submodule update --init -- hs-pbt to check out the pinned runtime'

    suite=$1
    set -- --system-ghc --no-install-ghc
    if [ "$suite" = reference ]; then
        # Stack prepends its own tools to PATH. Pass the checked executable by path.
        HLINT=$(python3 "$root/test/source_policy.py" print-hlint)
        export HLINT
        export STACK_YAML="$root/stack.yaml"
        target=cost-translate:test:cost-translate-test
        # The examples build the CLI and runtime that the reference tests invoke.
        make -C examples check STACK="stack $*"
    else
        export STACK_YAML="$root/integration/stack.yaml"
        target=cost-translate-integration
    fi
    exec sh scripts/stack-test.sh "$@" "$target" --ghc-options='-Wall -Werror'
fi

command -v cabal >/dev/null 2>&1 || die 'cabal is required for validation'
command -v python3 >/dev/null 2>&1 || die 'python3 is required for validation'
sh "$root/scripts/check-source.sh"
sh "$root/scripts/check-shell.sh"
sh "$root/scripts/check-hlint.sh"
python3 "$root/test/compiler_preflight.py"
python3 "$root/test/source_policy.py" --ghc "$compiler" --self-test
python3 "$root/test/staged_policy.py" --ghc "$compiler" --self-test
python3 "$root/test/comment_policy.py" --ghc "$compiler" --self-test --check
python3 "$root/test/stack_test.py"
python3 "$root/test/examples_check.py"
cabal_with_ghc() {
    cabal "$@" --with-compiler="$compiler" --with-hc-pkg="$package_tool" --ghc-options='-Wall -Werror'
}

cabal_with_ghc build exe:cost-translate test:cost-translate-test
translator=$(cabal_with_ghc list-bin exe:cost-translate)
translator_dir=$(dirname -- "$translator")
export PATH="$translator_dir:$PATH"
cabal_with_ghc test cost-translate-test \
    --test-options='diagnostics generated-module-name-diagnostic whole-module-failure test-selection fixture-policy' \
    --test-show-details=direct
