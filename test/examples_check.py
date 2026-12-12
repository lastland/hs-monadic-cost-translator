#!/usr/bin/env python3
"""Exercise the examples Makefile in a disposable Git checkout without Stack."""

from __future__ import annotations

import os
from pathlib import Path
import shutil
import subprocess
import tempfile
from typing import Final
import unittest


ROOT: Final[Path] = Path(__file__).resolve().parents[1]
FAKE_STACK: Final[str] = """#!/bin/sh
set -eu
[ "$1" != build ] || exit 0
shift 2  # exec --
case "$1" in
    cost-translate)
        echo "new log" > "$3.log"
        sed 's/ where/M where/' "$2" > "$3"
        if [ -n "${FAIL_TRANSLATION-}" ]; then
            echo "fixture translation failed" >&2
            exit 1
        fi
        ;;
    runghc) cp DatatypesM.hs "$SAMPLE" ;;
    *) exit 1 ;;
esac
"""


class ExamplesCheckTests(unittest.TestCase):
    root: Path
    examples: Path
    sample: Path
    env: dict[str, str]

    def setUp(self) -> None:
        temporary = tempfile.TemporaryDirectory(prefix="examples check ")
        self.addCleanup(temporary.cleanup)
        directory = Path(temporary.name).resolve()
        self.root = directory / "checkout"
        self.examples = self.root / "examples"
        self.examples.mkdir(parents=True)
        self.sample = directory / "sample"
        self.env = {
            "PATH": str(directory) + os.pathsep + os.environ["PATH"],
            "HOME": str(directory),
            "TMPDIR": str(directory),
            "LC_ALL": "C",
            "GIT_CONFIG_NOSYSTEM": "1",
            "GIT_CONFIG_GLOBAL": os.devnull,
            "SAMPLE": str(self.sample),
        }
        stack = directory / "stack"
        stack.write_text(FAKE_STACK, encoding="utf-8")
        stack.chmod(0o755)

        shutil.copyfile(ROOT / "examples/Makefile", self.examples / "Makefile")
        shutil.copytree(ROOT / "examples/checks", self.examples / "checks")
        (self.examples / "Basic.hs").write_bytes(b"module Basic where\n")
        (self.examples / "BasicM.hs").write_bytes(b"module BasicM where\n")
        (self.examples / "Datatypes.hs").write_bytes(b"module Datatypes where\n")
        (self.examples / "DatatypesM.hs").write_bytes(b"-- staged translation\n")
        self.git("init", "--quiet")
        self.git("add", "examples")
        # Only the working tree has the current translation and the existing log.
        (self.examples / "DatatypesM.hs").write_bytes(b"module DatatypesM where\n")
        (self.examples / "BasicM.hs.log").write_bytes(b"existing log\n")

    def git(self, *arguments: str) -> None:
        subprocess.run(["git", *arguments], cwd=self.root, env=self.env, check=True)

    def state(self) -> tuple[bytes, dict[Path, bytes]]:
        return (self.root / ".git/index").read_bytes(), {
            path.relative_to(self.root): path.read_bytes()
            for path in self.root.rglob("*")
            if ".git" not in path.parts and path.is_file()
        }

    def check_examples(self, *, failure: str | None = None) -> None:
        before = self.state()
        # Silence recipe echoes so a filename must appear in the diagnostic.
        result = subprocess.run(
            ["make", "-s", "-C", "examples", "check"], cwd=self.root, env=self.env,
            text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=10,
        )
        self.assertEqual(self.state(), before, "check changed the index or working files")
        if failure is None:
            self.assertEqual(result.returncode, 0, result.stdout)
        else:
            self.assertNotEqual(result.returncode, 0, result.stdout)
            self.assertIn(failure, result.stdout)

    def test_current_working_translations_pass(self) -> None:
        self.check_examples()

    def test_stale_translation_fails_but_sample_uses_fresh_output(self) -> None:
        (self.examples / "DatatypesM.hs").write_bytes(b"-- stale translation\n")
        self.check_examples(failure="DatatypesM.hs")
        self.assertEqual(self.sample.read_bytes(), b"module DatatypesM where\n")

    def test_missing_translation_fails(self) -> None:
        (self.examples / "BasicM.hs").unlink()
        self.check_examples(failure="BasicM.hs")

    def test_obsolete_translation_fails(self) -> None:
        (self.examples / "ObsoleteM.hs").write_bytes(b"module ObsoleteM where\n")
        self.check_examples(failure="ObsoleteM.hs")

    def test_translator_failure_propagates_even_with_matching_output(self) -> None:
        self.env["FAIL_TRANSLATION"] = "1"
        self.check_examples(failure="fixture translation failed")


if __name__ == "__main__":
    unittest.main()
