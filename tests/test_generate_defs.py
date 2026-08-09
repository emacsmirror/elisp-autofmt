#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later

import shutil
import subprocess
import unittest
import tempfile

import os

from typing import (
    Any,
    Dict,
)

EMACS_BIN = "emacs"
VERBOSE = os.environ.get('VERBOSE', False)
TEMP_LOCAL = ""
# TEMP_LOCAL = "/tmp/out"

if TEMP_LOCAL:
    if not os.path.exists(TEMP_LOCAL):
        os.makedirs(TEMP_LOCAL)

BASE_DIR = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..'))


def generate_defs_builtin(output: str) -> None:
    cmd = (
        EMACS_BIN,
        "--batch",
        "-l", os.path.join(BASE_DIR, "elisp-autofmt.el"),
        "--eval", (
            "(progn"
            "(setq elisp-autofmt-debug-mode t)"
            ")"
        ),
        "-f", "elisp-autofmt--gen-builtin-defs",
    )
    env = os.environ.copy()
    env.update({
        "ELISP_AUTOFMT_OUTPUT": output,
    })
    subprocess.check_call(cmd, env=env)


def generate_defs_package(output: str, package: str) -> None:
    cmd = (
        EMACS_BIN,
        "--batch",
        "-l", os.path.join(BASE_DIR, "elisp-autofmt.el"),
        "--eval", (
            "(progn"
            "(setq elisp-autofmt-debug-mode t)"
            ")"
        ),
        "-f", "elisp-autofmt--gen-package-defs",
    )
    env = os.environ.copy()
    env.update({
        "ELISP_AUTOFMT_OUTPUT": output,
        "ELISP_AUTOFMT_PACKAGE": package,
    })
    subprocess.check_call(cmd, env=env)


def generate_defs_package_as_json(package: str) -> Dict[Any, Any]:
    import json
    with tempfile.TemporaryDirectory() as d:
        if TEMP_LOCAL:
            d = TEMP_LOCAL
        p = os.path.join(d, package + ".out.json")
        generate_defs_package(p, package)
        with open(p, 'r', encoding='utf-8') as fh:
            result = json.load(fh)
    assert type(result) is dict
    return result


def generate_defs_builtin_as_json() -> Dict[Any, Any]:
    import json
    with tempfile.TemporaryDirectory() as d:
        if TEMP_LOCAL:
            d = TEMP_LOCAL
        p = os.path.join(d, "emacs.out.json")
        generate_defs_builtin(p)
        with open(p, 'r', encoding='utf-8') as fh:
            result = json.load(fh)
    assert type(result) is dict
    return result


class SimpleTestBuiltinPackage_SubrX(unittest.TestCase):
    def test_check_simple(self) -> None:
        data = generate_defs_package_as_json("subr-x")
        self.assertEqual(data['functions']['string-join'], ['func', 1, 2, {}])
        self.assertEqual(data['functions']['named-let'], ['macro', 2, 'many', {'indent': 2}])


class SimpleTestBuiltinPackage_Subr(unittest.TestCase):
    def test_check_simple(self) -> None:
        data = generate_defs_package_as_json("subr")
        self.assertEqual(data['functions']['with-syntax-table'], ['macro', 1, 'many', {'indent': 1}])
        self.assertEqual(data['functions']['defvar-local'], ['macro', 1, 'many', {'doc-string': 3, 'indent': 'defun'}])


class SimpleTestBuiltinPackage_Simple(unittest.TestCase):
    def test_check_simple(self) -> None:
        data = generate_defs_package_as_json("simple")
        self.assertEqual(data['functions']['backward-word'], ['func', 0, 1, {}])
        self.assertEqual(data['functions']['shell-command-on-region'], ['func', 3, 8, {}])


class SimpleTestBuiltinPackage_File(unittest.TestCase):
    def test_check_simple(self) -> None:
        data = generate_defs_package_as_json("files")
        self.assertEqual(data['functions']['directory-abbrev-make-regexp'], ['func', 1, 1, {}])
        self.assertEqual(data['functions']['insert-directory-safely'], ['func', 2, 4, {}])


class SimpleTestBuiltin(unittest.TestCase):
    def test_check_simple(self) -> None:
        data = generate_defs_builtin_as_json()
        self.assertEqual(data['functions']['file-attributes'], ['func', 1, 2, {}])
        self.assertEqual(data['functions']['string-prefix-p'], ['func', 2, 3, {}])


# Every definition carries a `declare`, so `--gen-defs` writes no null hints
# and this fixture can only fail the test below on the `stdin` defect.
LOCAL_PACKAGE_SOURCE = """\
;;; fixture.el --- Fixture -*- lexical-binding: t -*-
(defmacro fixture-indent (spec &rest body)
  "Doc."
  (declare (indent 1))
  `(progn ,spec ,@body))
(provide 'fixture)
"""

# Deliberately mis-indented, correcting it needs the `(declare (indent 1))` above.
LOCAL_PACKAGE_USER_HEAD = """\
(defun user ()
  (fixture-indent ((a 1))
          (list a a)))
"""

# A `.`-prefixed path is buffer relative.
LOCAL_PACKAGE_USER_TAIL = """\
;; Local Variables:
;; elisp-autofmt-load-packages-local: ("./fixture.el")
;; End:
"""

# Padding, enough to push the buffer past the pipe capacity (see the test).
LOCAL_PACKAGE_PAD_NUM = 2000


class LocalPackagePathColdCache(unittest.TestCase):
    """Formatting must run when a local package path has to generate its cache.

    Generating it runs ``--gen-defs`` as a sub-process, which takes its input and
    output as arguments and never reads ``stdin``. Sending it the buffer anyway
    lets it exit before the send completes, closing the pipe.
    """

    def test_cold_cache_large_buffer(self) -> None:
        """A buffer larger than the pipe capacity must still be formatted.

        Below the pipe capacity (64 KiB on Linux) the send completes before
        ``--gen-defs`` has a chance to exit and nothing goes wrong, above it the
        write blocks and always fails with "Output file descriptor ... is closed".
        The padding is what makes this deterministic rather than a timing race.

        The input is mis-indented on purpose. A failure here leaves the buffer
        untouched, so an already formatted input would pass either way.
        """
        import json

        pad = ''.join(
            '(defun pad-{:d} ()\n  (list 1 2 3))\n'.format(i)
            for i in range(LOCAL_PACKAGE_PAD_NUM)
        )
        source = LOCAL_PACKAGE_USER_HEAD + pad + LOCAL_PACKAGE_USER_TAIL
        self.assertGreater(len(source), 65536, 'padding no longer exceeds the pipe capacity')

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL
            for name, text in (("fixture.el", LOCAL_PACKAGE_SOURCE), ("main.el", source)):
                with open(os.path.join(temp_dir, name), 'w', encoding='utf-8') as fh:
                    fh.write(text)
            source_path = os.path.join(temp_dir, "main.el")
            # A directory that does not exist yet, so the cache is always cold.
            cache_dir = os.path.join(temp_dir, "cache")

            proc = subprocess.run(
                (
                    EMACS_BIN,
                    "--batch",
                    "--eval", "(setq enable-local-variables :safe)",
                    "--eval", "(setq elisp-autofmt-cache-directory {:s})".format(json.dumps(cache_dir)),
                    "--load", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                    source_path,
                    "--eval", "(progn (elisp-autofmt-buffer) (save-buffer))",
                ),
                capture_output=True,
                text=True,
            )
            self.assertEqual(proc.returncode, 0, 'emacs failed:\n{:s}'.format(proc.stderr))
            self.assertEqual(proc.stderr, '')

            with open(source_path, 'r', encoding='utf-8') as fh:
                result = fh.read()

        # The mis-indentation was corrected using the macro's `(declare (indent 1))`,
        # which only happens when the definitions were generated and read back.
        self.assertIn("(fixture-indent ((a 1))\n    (list a a))", result)


def global_setup() -> Any:
    data = None
    # shutil.rmtree(TEMP_LOCAL, ignore_errors=True)
    return data


def global_teardown(_data: Any) -> None:
    # shutil.rmtree(TEMP_LOCAL, ignore_errors=True)
    pass


if __name__ == '__main__':
    data = global_setup()
    unittest.main(exit=False)
    global_teardown(data)
