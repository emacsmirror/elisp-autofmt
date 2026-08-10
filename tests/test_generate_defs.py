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


def emacs_format_file(
        source_path: str,
        cache_dir: str,
        extra_eval: tuple[str, ...] = (),
) -> tuple[str, str, int]:
    """Format SOURCE_PATH in a batch Emacs using CACHE_DIR for its definitions.

    Return the resulting text, the ``stderr`` and the exit-code.
    """
    import json

    proc = subprocess.run(
        (
            EMACS_BIN,
            "--batch",
            "--eval", "(setq enable-local-variables :safe)",
            "--eval", "(setq elisp-autofmt-cache-directory {:s})".format(json.dumps(cache_dir)),
            "--load", os.path.join(BASE_DIR, "elisp-autofmt.el"),
            *extra_eval,
            source_path,
            "--eval", "(progn (elisp-autofmt-buffer) (write-region nil nil (buffer-file-name) nil 0))",
        ),
        check=False,
        capture_output=True,
        text=True,
    )
    with open(source_path, 'r', encoding='utf-8') as fh:
        return fh.read(), proc.stderr, proc.returncode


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


class PackageDefsNotLoaded(unittest.TestCase):
    """A package the running Emacs never loaded must not write a cache.

    Definitions come from ``load-history``, which holds nothing for it, so an
    empty table was written and reported as generated. Being newer than the
    package source, that file was treated as up to date from then on, so the
    real definitions were never picked up on any later run either.

    Formatting always skips the ``require`` (arbitrary code must not be loaded
    to format a file), which is what makes this the common case rather than
    an obscure one.
    """

    @staticmethod
    def _generate_skipping_require(output: str, package: str, preload: bool) -> str:
        import json

        cmd = [
            EMACS_BIN,
            "--batch",
            "-Q",
            "-l", os.path.join(BASE_DIR, "elisp-autofmt.el"),
        ]
        if preload:
            cmd.extend(("--eval", "(require '{:s})".format(package)))
        cmd.extend((
            "--eval",
            '(princ (format "%S" (elisp-autofmt--cache-api-generate-for-package {:s} {:s} t)))'.format(
                json.dumps(output), json.dumps(package),
            ),
        ))
        proc = subprocess.run(tuple(cmd), check=True, capture_output=True, text=True)
        return proc.stdout

    def test_unloaded_package_writes_nothing(self) -> None:
        """Nothing may be written, and the failure has to be reported."""
        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL
            output = os.path.join(temp_dir, "not-loaded.json")
            self.assertEqual(self._generate_skipping_require(output, "ert", False), 'nil')
            self.assertFalse(os.path.exists(output))

    def test_loaded_package_writes_definitions(self) -> None:
        """The same call must succeed once the package is loaded.

        Without this the test above would pass on a writer that never works.
        """
        import json

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL
            output = os.path.join(temp_dir, "loaded.json")
            self.assertEqual(self._generate_skipping_require(output, "ert", True), 't')
            with open(output, 'r', encoding='utf-8') as fh:
                data = json.load(fh)
        self.assertEqual(data['functions']['ert-deftest'][0], 'macro')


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

# A missing path listed beside a valid one, generating its cache always fails.
LOCAL_PACKAGE_USER_TAIL_PARTIAL = """\
;; Local Variables:
;; elisp-autofmt-load-packages-local: ("./fixture.el" "./nope.el")
;; End:
"""

# A parent relative path, the doc-string sanctions any path beginning with ".".
LOCAL_PACKAGE_USER_TAIL_PARENT = """\
;; Local Variables:
;; elisp-autofmt-load-packages-local: ("../fixture.el")
;; End:
"""

# A package name that is not on the `load-path`, beside a valid path.
LOCAL_PACKAGE_USER_TAIL_UNKNOWN = """\
;; Local Variables:
;; elisp-autofmt-load-packages-local: ("./fixture.el" "no-such-package-xyz")
;; End:
"""

# A directory listed beside a valid path, "." always exists.
LOCAL_PACKAGE_USER_TAIL_DIRECTORY = """\
;; Local Variables:
;; elisp-autofmt-load-packages-local: ("./fixture.el" ".")
;; End:
"""

# A package on the `load-path` this Emacs never loads, beside a valid path.
# `ert` is the readme's own example and a batch Emacs has no reason to load it.
LOCAL_PACKAGE_USER_TAIL_UNLOADED = """\
;; Local Variables:
;; elisp-autofmt-load-packages-local: ("./fixture.el" "ert")
;; End:
"""

# The indentation `fixture-indent` declares, only reachable via its definitions.
LOCAL_PACKAGE_FORMATTED = "(fixture-indent ((a 1))\n    (list a a))"

# Padding, enough to push the buffer past the pipe capacity (see the test).
LOCAL_PACKAGE_PAD_NUM = 2000


def format_with_fixture(source: str, extra_eval: tuple[str, ...] = ()) -> tuple[str, str, int]:
    """Format SOURCE as "main.el", written beside "fixture.el".

    Return the resulting text, the ``stderr`` and the exit-code.

    Neither name is an argument. "fixture.el" is named by the local variables
    in every ``LOCAL_PACKAGE_USER_TAIL*`` and by ``(provide 'fixture)`` in
    ``LOCAL_PACKAGE_SOURCE``, so it belongs to that data rather than to this
    function. Passing a name that did not match would leave the entry pointing
    at a file that is not there, which is the failure some of these tests
    induce on purpose, so they would keep passing for the wrong reason.
    Nothing refers to "main.el", it is only the file being formatted.
    """
    with tempfile.TemporaryDirectory() as temp_dir:
        if TEMP_LOCAL:
            temp_dir = TEMP_LOCAL

        source_path = os.path.join(temp_dir, "main.el")
        for filepath, text in (
                (os.path.join(temp_dir, "fixture.el"), LOCAL_PACKAGE_SOURCE),
                (source_path, source),
        ):
            with open(filepath, 'w', encoding='utf-8') as fh:
                fh.write(text)

        return emacs_format_file(
            source_path,
            # A directory that does not exist yet, so the cache is always cold.
            os.path.join(temp_dir, "cache"),
            extra_eval,
        )


# Mis-indented, needing nothing but the built-in definitions to correct.
FORMAT_RESULT_SOURCE = """\
(defun user (a b)
      (+ a b))
"""

FORMAT_RESULT_FORMATTED = "(defun user (a b)\n  (+ a b))\n"


def emacs_format_eval_result(source: str, extra_eval: tuple[str, ...] = ()) -> tuple[str, str]:
    """Format SOURCE in a batch Emacs, returning what the format call evaluated to.

    Return that value printed, and the ``stderr``.
    """
    with tempfile.TemporaryDirectory() as temp_dir:
        if TEMP_LOCAL:
            temp_dir = TEMP_LOCAL

        source_path = os.path.join(temp_dir, "main.el")
        with open(source_path, 'w', encoding='utf-8') as fh:
            fh.write(source)

        import json
        proc = subprocess.run(
            (
                EMACS_BIN,
                "--batch",
                "--eval", "(setq elisp-autofmt-cache-directory {:s})".format(
                    json.dumps(os.path.join(temp_dir, "cache")),
                ),
                "--load", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                *extra_eval,
                source_path,
                # `buffer-list` order is not the argument order, find the file buffer.
                "--eval", (
                    "(dolist (buf (buffer-list))"
                    "(with-current-buffer buf"
                    "(when (buffer-file-name)"
                    "(princ (format \"%S\" (elisp-autofmt-buffer))))))"
                ),
            ),
            check=False,
            capture_output=True,
            text=True,
        )
        return proc.stdout, proc.stderr


def elisp_autofmt_cmd(filepath: str, home_dir: str, args: tuple[str, ...] = ()) -> tuple[str, str, int]:
    """Run ``elisp-autofmt-cmd.py`` on FILEPATH, caching under HOME_DIR.

    ``elisp-autofmt-cache-directory`` has no command line option, it derives
    from ``user-emacs-directory``, so HOME_DIR is what keeps the test off the
    cache of whoever runs it.

    Return the ``stdout``, the ``stderr`` and the exit-code.
    """
    env = os.environ.copy()
    env["HOME"] = home_dir
    # `user-emacs-directory' resolves through this before HOME when the
    # caller's environment exports it (common), reaching the real cache of
    # whoever runs the tests - reading it, and regenerating over it.
    env["XDG_CONFIG_HOME"] = os.path.join(home_dir, ".config")
    proc = subprocess.run(
        ("python3", os.path.join(BASE_DIR, "elisp-autofmt-cmd.py"), *args, filepath),
        check=False,
        capture_output=True,
        text=True,
        env=env,
    )
    return proc.stdout, proc.stderr, proc.returncode


class FormatResultReported(unittest.TestCase):
    """Formatting must report whether the result was written.

    Callers act on this to tell a formatted buffer from one left as it was,
    the command line tool exits non-zero on the difference. Every success path
    returned whatever its last call happened to evaluate to instead, so writing
    to a file (``write-region`` returns nil) and an already formatted buffer
    under ``elisp-autofmt-use-diff-range`` both reported failure.

    The command line tool is covered here in its default mode, where the whole
    of it was broken - the file was written correctly and the exit code then
    called it a failure.
    """

    def test_command_line_writes_file(self) -> None:
        """The default mode must write the file and exit zero."""
        with tempfile.TemporaryDirectory() as temp_dir:
            source_path = os.path.join(temp_dir, "main.el")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(FORMAT_RESULT_SOURCE)

            _stdout, stderr, returncode = elisp_autofmt_cmd(source_path, temp_dir)
            self.assertEqual(returncode, 0, 'formatting failed:\n{:s}'.format(stderr))
            with open(source_path, 'r', encoding='utf-8') as fh:
                self.assertEqual(fh.read(), FORMAT_RESULT_FORMATTED)

            # Again, now that there is nothing to change.
            _stdout, stderr, returncode = elisp_autofmt_cmd(source_path, temp_dir)
            self.assertEqual(returncode, 0, 'formatting failed:\n{:s}'.format(stderr))

    def test_command_line_continues_past_failure(self) -> None:
        """A file that fails must not stop the files after it.

        The batch loop signaled at the first failure, so every file after
        it was left untouched, while nothing named the files skipped - a
        caller fixing the reported file takes the rest for done.
        """
        with tempfile.TemporaryDirectory() as temp_dir:
            bad_path = os.path.join(temp_dir, "bad.el")
            good_path = os.path.join(temp_dir, "good.el")
            with open(bad_path, 'w', encoding='utf-8') as fh:
                fh.write("(defun broken (\n")
            with open(good_path, 'w', encoding='utf-8') as fh:
                fh.write(FORMAT_RESULT_SOURCE)

            # Files are reached in argument order, so the bad file (the
            # first argument) is the one that must not stop "good.el".
            _stdout, stderr, returncode = elisp_autofmt_cmd(good_path, temp_dir, (bad_path,))
            self.assertNotEqual(returncode, 0, 'a failed file must exit non-zero:\n{:s}'.format(stderr))
            with open(good_path, 'r', encoding='utf-8') as fh:
                self.assertEqual(fh.read(), FORMAT_RESULT_FORMATTED)

    def test_command_line_stdout(self) -> None:
        """The ``--stdout`` mode must print the result and exit zero."""
        with tempfile.TemporaryDirectory() as temp_dir:
            source_path = os.path.join(temp_dir, "main.el")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(FORMAT_RESULT_SOURCE)

            stdout, stderr, returncode = elisp_autofmt_cmd(source_path, temp_dir, ("--stdout",))
            self.assertEqual(returncode, 0, 'formatting failed:\n{:s}'.format(stderr))
            self.assertEqual(stdout, FORMAT_RESULT_FORMATTED)

    def test_diff_range_already_formatted(self) -> None:
        """A buffer needing no change under a diff range must report written.

        The range is empty in this case, so the branch updating the buffer is
        skipped, which is what used to decide the result.
        """
        stdout, stderr = emacs_format_eval_result(
            FORMAT_RESULT_FORMATTED,
            ("--eval", "(setq elisp-autofmt-use-diff-range t)"),
        )
        self.assertEqual(stdout, 't', 'reported not written:\n{:s}'.format(stderr))

    def test_buffer_formatted(self) -> None:
        """A buffer that was re-indented must report written."""
        stdout, stderr = emacs_format_eval_result(FORMAT_RESULT_SOURCE)
        self.assertEqual(stdout, 't', 'reported not written:\n{:s}'.format(stderr))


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
        pad = ''.join(
            '(defun pad-{:d} ()\n  (list 1 2 3))\n'.format(i)
            for i in range(LOCAL_PACKAGE_PAD_NUM)
        )
        source = LOCAL_PACKAGE_USER_HEAD + pad + LOCAL_PACKAGE_USER_TAIL
        self.assertGreater(len(source), 65536, 'padding no longer exceeds the pipe capacity')

        result, stderr, returncode = format_with_fixture(source)

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertEqual(stderr, '')
        # The mis-indentation was corrected using the macro's `(declare (indent 1))`,
        # which only happens when the definitions were generated and read back.
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)


class LocalPackageNotLoaded(unittest.TestCase):
    """A package this Emacs never loaded must be reported, not stop the format.

    Formatting never requires a package, so its definitions are only there when
    the session happens to have loaded it. That makes "not loaded" the usual
    outcome for a name the user lists rather than a failure - a batch Emacs
    loads almost nothing, so treating it as one leaves such a buffer
    unformatted for good.

    A name that is not on the ``load-path`` at all is the same outcome with
    a different report, this Emacs has no definitions to offer either way.
    A local path is the opposite case, see `LocalPackagePathFailure`.
    """

    def test_unloaded_package_still_formats(self) -> None:
        """An unloaded package must be reported while the other entries apply."""
        result, stderr, returncode = format_with_fixture(
            LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL_UNLOADED,
        )
        self.assertEqual(returncode, 0)
        # Named, so the absent definitions are not a silent difference.
        self.assertIn('no definitions loaded for ert', stderr)
        self.assertNotIn('not formatted', stderr)
        # Formatted using `fixture.el`, whose definitions were unaffected.
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)

    def test_unknown_package_still_formats(self) -> None:
        """A package that is not on the ``load-path`` must not stop the format.

        ``find-library-name`` signals for an unknown name, which escaped as an
        unhandled error. Treating it as a failure was no better: a shared
        directory local can name a package only some machines have installed,
        which left every buffer in the project unformatted on the machines
        without it.
        """
        result, stderr, returncode = format_with_fixture(
            LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL_UNKNOWN,
        )
        self.assertEqual(returncode, 0)
        self.assertIn('unable to find library', stderr)
        self.assertNotIn('not formatted', stderr)
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)


class LocalPackagePathFailure(unittest.TestCase):
    """An entry whose definitions cannot be provided must stop the format.

    Formatting without them collapses the lines depending on them and saves
    that, which is the same harm missing built-in definitions cause, so the
    buffer is left alone. What must never happen is a signal, nor a cache
    name passed on for a file that was never written.

    An entry with an out of date cache is not this case, that still counts
    as available - see `LocalPackageStaleCacheFallback`.
    """

    def test_missing_path_leaves_buffer(self) -> None:
        """A path that cannot be read must be reported and the buffer left alone.

        Returning the cache name for a failed run passed the formatter a file
        that was never written, which failed the whole run with a trace-back.
        """
        result, stderr, returncode = format_with_fixture(
            LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL_PARTIAL,
        )
        self.assertEqual(returncode, 0)
        # The entry that is not there names itself, instead of a trace-back.
        self.assertIn('unable to find file', stderr)
        self.assertNotIn('Traceback', stderr)
        self.assertIn('not formatted', stderr)
        # Left as it was, rather than re-indented without those definitions.
        self.assertNotIn(LOCAL_PACKAGE_FORMATTED, result)

    def test_directory_entry_is_reported(self) -> None:
        """A directory entry must name itself, not crash ``--gen-defs``.

        ``file-exists-p`` is happy with a directory, so the entry reached
        `--gen-defs` which died opening it with a Python trace-back.
        """
        result, stderr, returncode = format_with_fixture(
            LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL_DIRECTORY,
        )
        self.assertEqual(returncode, 0)
        self.assertIn('not a regular file', stderr)
        self.assertNotIn('Traceback', stderr)
        self.assertIn('not formatted', stderr)
        self.assertNotIn(LOCAL_PACKAGE_FORMATTED, result)

    def test_missing_program_is_reported(self) -> None:
        """A program that cannot be spawned must be reported, not signaled.

        Cache generation runs before the handler that protects formatting, so
        this escaped as an unhandled error with a backtrace, aborting the
        command (and the save when formatting on save).

        ``elisp-autofmt-debug-extra-info`` is the setting a user turns on when
        their setup is broken, which is exactly this case, and it reports the
        exit code of a command that never ran.
        """
        _result, stderr, returncode = format_with_fixture(
            LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL,
            (
                "--eval", '(setq elisp-autofmt-python-bin "/nonexistent/python3")',
                "--eval", '(setq elisp-autofmt-debug-extra-info t)',
            ),
        )
        self.assertEqual(returncode, 0)
        self.assertIn('program not found', stderr)
        # An unhandled signal prints the failing form, `message` output does not.
        self.assertNotIn('make-process(', stderr)


class CacheFilePermissions(unittest.TestCase):
    """A cache must follow the umask, not the temporary's private mode.

    ``make-temp-file`` and ``mkstemp`` create their file readable by its
    owner alone and the rename into place keeps that, so a shared cache
    directory collected files the next user could not read.
    """

    def test_cache_follows_umask(self) -> None:
        """A cache written under umask 022 must be group & world readable."""
        if os.name != 'posix':
            self.skipTest('needs POSIX file permissions')
        import stat

        umask_prev = os.umask(0o022)
        try:
            with tempfile.TemporaryDirectory() as temp_dir:
                if TEMP_LOCAL:
                    temp_dir = TEMP_LOCAL

                source_path = os.path.join(temp_dir, "main.el")
                for filepath, text in (
                        (os.path.join(temp_dir, "fixture.el"), LOCAL_PACKAGE_SOURCE),
                        (source_path, LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL),
                ):
                    with open(filepath, 'w', encoding='utf-8') as fh:
                        fh.write(text)

                cache_dir = os.path.join(temp_dir, "cache")
                _result, stderr, returncode = emacs_format_file(source_path, cache_dir)

                # Both writers: the built-in cache comes from EMACS itself,
                # the fixture's ".external.json" from Python's `--gen-defs`.
                modes = {
                    name: stat.S_IMODE(os.stat(os.path.join(cache_dir, name)).st_mode)
                    for name in os.listdir(cache_dir)
                }
        finally:
            os.umask(umask_prev)

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertNotEqual(modes, {})
        for name, mode in modes.items():
            self.assertEqual(mode & 0o044, 0o044, '{:s} has mode {:o}'.format(name, mode))


class CacheNameNearLimit(unittest.TestCase):
    """A cache name near NAME_MAX must still be written.

    The temporary appended to the cache's own name, which URL-hexifying has
    already inflated, so a source whose cache name was valid failed to
    write once the temporary's additions pushed it over the limit.
    """

    def test_long_name_formats(self) -> None:
        """A cache name that fits NAME_MAX must survive the temporary."""
        from urllib.parse import quote

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            # Grow the fixture's name until the cache name is close to the
            # common 255 byte NAME_MAX, leaving no room for additions.
            # Only unreserved characters, so hexifying is length-preserving.
            cache_suffix = ".external.json"
            dir_hexified = len(quote(os.path.join(temp_dir, ''), safe='-_.~'))
            name_budget = 252 - len(cache_suffix) - len(".el") - dir_hexified
            if name_budget < 16:
                self.skipTest('temporary directory path too long')

            fixture_name = 'f' * name_budget + '.el'
            source_path = os.path.join(temp_dir, "main.el")
            tail = (
                ";; Local Variables:\n"
                ";; elisp-autofmt-load-packages-local: (\"./{:s}\")\n"
                ";; End:\n"
            ).format(fixture_name)
            for filepath, text in (
                    (os.path.join(temp_dir, fixture_name), LOCAL_PACKAGE_SOURCE),
                    (source_path, LOCAL_PACKAGE_USER_HEAD + tail),
            ):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write(text)

            result, stderr, returncode = emacs_format_file(
                source_path,
                os.path.join(temp_dir, "cache"),
            )

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertNotIn('File name too long', stderr)
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)


class LocalPackageStaleCacheFallback(unittest.TestCase):
    """A cache that cannot be regenerated must still be used.

    Dropping the name discarded a cache that was already written and
    perfectly readable, silently formatting without those definitions and
    writing the buffer back with the wrong indentation on save.
    """

    def test_broken_source_uses_previous_cache(self) -> None:
        """An unparsable source must fall back to the cache from before it."""
        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            fixture_path = os.path.join(temp_dir, "fixture.el")
            source_path = os.path.join(temp_dir, "main.el")
            cache_dir = os.path.join(temp_dir, "cache")
            source = LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL

            for filepath, text in (
                    (fixture_path, LOCAL_PACKAGE_SOURCE),
                    (source_path, source),
            ):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write(text)

            # Write the cache, so there is something to fall back to.
            result, stderr, returncode = emacs_format_file(source_path, cache_dir)
            self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
            self.assertIn(LOCAL_PACKAGE_FORMATTED, result)

            # Break the fixture so `--gen-defs` fails, and date it ahead of
            # the cache so regenerating is attempted rather than skipped.
            with open(fixture_path, 'w', encoding='utf-8') as fh:
                fh.write(LOCAL_PACKAGE_SOURCE + '(defmacro broken\n')
            fixture_time = os.path.getmtime(fixture_path) + 10.0
            os.utime(fixture_path, (fixture_time, fixture_time))

            # Mis-indent again, an already formatted buffer would pass anyway.
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(source)

            result, stderr, returncode = emacs_format_file(source_path, cache_dir)

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)


# Logs each `--gen-defs` call and fails it, anything else runs for real.
GEN_DEFS_COUNTING_WRAPPER = """\
#!/bin/sh
for arg in "$@"; do
  if [ "$arg" = "--gen-defs" ]; then
    echo run >> "{log:s}"
    exit 1
  fi
done
exec {python:s} "$@"
"""


class AbandonedTemporariesRemoved(unittest.TestCase):
    """Temporaries left by a killed writer must not accumulate.

    The cleanup on a failed write cannot run when the process is killed
    outright, and nothing else removed them, so they piled up in the cache
    directory until cleared by hand.
    """

    def test_stale_temporary_is_removed(self) -> None:
        """An old temporary goes, one being written right now stays."""
        import json
        import time

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            cache_dir = os.path.join(temp_dir, "cache")
            os.makedirs(cache_dir, exist_ok=True)

            stale = os.path.join(cache_dir, "abandoned.json.AAAA.incomplete")
            fresh = os.path.join(cache_dir, "in-progress.json.BBBB.incomplete")
            for filepath in (stale, fresh):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write('{\n')
            old = time.time() - (60 * 60 * 24)
            os.utime(stale, (old, old))

            source_path = os.path.join(temp_dir, "main.el")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(UNWRITABLE_SOURCE)

            _result, stderr, returncode = emacs_format_file(source_path, cache_dir)

            names = sorted(os.listdir(cache_dir))

            self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
            self.assertNotIn(os.path.basename(stale), names)
            self.assertIn(os.path.basename(fresh), names)

            # Again with every cache up to date, nothing generates in this
            # session so the sweep is all that can remove the temporary.
            with open(stale, 'w', encoding='utf-8') as fh:
                fh.write('{\n')
            os.utime(stale, (old, old))
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(UNWRITABLE_SOURCE)

            _result, stderr, returncode = emacs_format_file(source_path, cache_dir)

            names = sorted(os.listdir(cache_dir))

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertNotIn(os.path.basename(stale), names)
        self.assertIn(os.path.basename(fresh), names)


class PackageDefsFollowTheSession(unittest.TestCase):
    """Package definitions must track the session, not the file time.

    They come from ``load-history``, which changes when the package is
    evaluated. Keying the cache on the file's modification time pinned it to
    whatever was loaded when it was first written, so re-evaluating a
    package never reached a formatted buffer.
    """

    PACKAGE_SOURCE = """\
;;; sessionpkg.el --- Fixture -*- lexical-binding: t -*-
(defmacro sessionpkg-mac (spec &rest body)
  "Doc."
  `(progn ,spec ,@body))
(provide 'sessionpkg)
"""

    def test_reevaluated_indent_is_picked_up(self) -> None:
        """An indent added after the cache was written must still apply."""
        import json

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            with open(os.path.join(temp_dir, "sessionpkg.el"), 'w', encoding='utf-8') as fh:
                fh.write(self.PACKAGE_SOURCE)
            source_path = os.path.join(temp_dir, "main.el")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write("(defun user ()\n  (sessionpkg-mac ((a 1))\n          (list a a)))\n")

            proc = subprocess.run(
                (
                    EMACS_BIN,
                    "--batch",
                    "--eval", "(setq elisp-autofmt-cache-directory {:s})".format(
                        json.dumps(os.path.join(temp_dir, "cache")),
                    ),
                    "--eval", "(add-to-list 'load-path {:s})".format(json.dumps(temp_dir)),
                    "--load", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                    "--eval", "(progn (require 'sessionpkg)"
                              " (setq-default elisp-autofmt-load-packages-local (list \"sessionpkg\")))",
                    source_path,
                    # Format, then declare the indent the way `eval-buffer` would
                    # and format again. The file is never written, so its
                    # modification time cannot report the change.
                    "--eval", "(progn (elisp-autofmt-buffer)"
                              " (put 'sessionpkg-mac 'lisp-indent-function 1)"
                              " (elisp-autofmt-buffer)"
                              " (write-region nil nil (buffer-file-name) nil 0))",
                ),
                check=False,
                capture_output=True,
                text=True,
            )
            with open(source_path, 'r', encoding='utf-8') as fh:
                result = fh.read()

        self.assertEqual(proc.returncode, 0, 'emacs failed:\n{:s}'.format(proc.stderr))
        self.assertIn("(sessionpkg-mac ((a 1))\n    (list a a))", result)


class PackageCacheNotRewritten(unittest.TestCase):
    """An unchanged package must not have its cache rewritten per format.

    The modification time cannot say whether the cache matches
    ``load-history``, so it was regenerated on every format, re-serializing
    and rewriting unchanged definitions on every save - a real cost for a
    large package, and disk churn for the cache directory.
    """

    def test_unchanged_defs_are_not_rewritten(self) -> None:
        """A second format in one session must leave the cache file alone."""
        import json

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            with open(os.path.join(temp_dir, "sessionpkg.el"), 'w', encoding='utf-8') as fh:
                fh.write(PackageDefsFollowTheSession.PACKAGE_SOURCE)
            source_path = os.path.join(temp_dir, "main.el")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write("(defun user ()\n  (sessionpkg-mac ((a 1))\n          (list a a)))\n")

            proc = subprocess.run(
                (
                    EMACS_BIN,
                    "--batch",
                    "--eval", "(setq elisp-autofmt-cache-directory {:s})".format(
                        json.dumps(os.path.join(temp_dir, "cache")),
                    ),
                    "--eval", "(add-to-list 'load-path {:s})".format(json.dumps(temp_dir)),
                    "--load", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                    "--eval", "(progn (require 'sessionpkg)"
                              " (setq-default elisp-autofmt-load-packages-local (list \"sessionpkg\")))",
                    source_path,
                    # The inode follows the rename that writes the cache, so
                    # an equal inode means the second format left it alone.
                    "--eval", "(progn (elisp-autofmt-buffer)"
                              " (let* ((cache (car (directory-files"
                              " elisp-autofmt-cache-directory t \"sessionpkg.*\\\\.json\\\\'\")))"
                              " (ino (file-attribute-inode-number (file-attributes cache))))"
                              " (elisp-autofmt-buffer)"
                              " (princ (format \"same-inode=%S\""
                              " (equal ino (file-attribute-inode-number (file-attributes cache)))))))",
                ),
                check=False,
                capture_output=True,
                text=True,
            )

        self.assertEqual(proc.returncode, 0, 'emacs failed:\n{:s}'.format(proc.stderr))
        self.assertIn('same-inode=t', proc.stdout)


class PackageLoadedMidSession(unittest.TestCase):
    """A package loaded after a format must contribute from then on.

    The first format finds nothing loaded and drops the entry. That outcome
    was memoized against the package file's modification time, which loading
    the package does not change, so the session that finally had the
    definitions was refused them - every later format reported the
    definitions as unavailable and left the buffer alone.
    """

    PACKAGE_SOURCE = """\
;;; latepkg.el --- Fixture -*- lexical-binding: t -*-
(defmacro latepkg-mac (spec &rest body)
  "Doc."
  (declare (indent 1))
  `(progn ,spec ,@body))
(provide 'latepkg)
"""

    def test_load_after_first_format_applies(self) -> None:
        """The second format must use definitions the first did not have."""
        import json

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            with open(os.path.join(temp_dir, "latepkg.el"), 'w', encoding='utf-8') as fh:
                fh.write(self.PACKAGE_SOURCE)
            source_path = os.path.join(temp_dir, "main.el")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write("(defun user ()\n  (latepkg-mac ((a 1))\n          (list a a)))\n")

            proc = subprocess.run(
                (
                    EMACS_BIN,
                    "--batch",
                    "--eval", "(setq elisp-autofmt-cache-directory {:s})".format(
                        json.dumps(os.path.join(temp_dir, "cache")),
                    ),
                    "--eval", "(add-to-list 'load-path {:s})".format(json.dumps(temp_dir)),
                    "--load", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                    "--eval", "(setq-default elisp-autofmt-load-packages-local (list \"latepkg\"))",
                    source_path,
                    # Format before the package is loaded, load it, format again.
                    # The second format failing quietly is the defect this
                    # covers, so its result must not be discarded.
                    "--eval", "(progn (elisp-autofmt-buffer)"
                              " (require 'latepkg)"
                              " (unless (elisp-autofmt-buffer)"
                              " (error \"the second format did not run\"))"
                              " (write-region nil nil (buffer-file-name) nil 0))",
                ),
                check=False,
                capture_output=True,
                text=True,
            )
            with open(source_path, 'r', encoding='utf-8') as fh:
                result = fh.read()

        self.assertEqual(proc.returncode, 0, 'emacs failed:\n{:s}'.format(proc.stderr))
        self.assertIn("(latepkg-mac ((a 1))\n    (list a a))", result)


class FailedGenerationNotRetried(unittest.TestCase):
    """Generating must not be retried while the source is unchanged.

    A source that cannot be read stays that way until it is edited, so
    retrying spawned a sub-process on every save, and once the repeat of
    the message was suppressed there was nothing to show for the wait.
    """

    def test_failed_generation_runs_once(self) -> None:
        """Two formats must only attempt the failing generation once."""
        if os.name != 'posix':
            self.skipTest('needs a POSIX shell')
        import json
        import sys

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            log_path = os.path.join(temp_dir, "gen-defs.log")
            wrapper = os.path.join(temp_dir, "python-wrapper")
            with open(wrapper, 'w', encoding='utf-8') as fh:
                fh.write(GEN_DEFS_COUNTING_WRAPPER.format(log=log_path, python=sys.executable))
            os.chmod(wrapper, 0o755)

            source_path = os.path.join(temp_dir, "main.el")
            for filepath, text in (
                    (os.path.join(temp_dir, "fixture.el"), LOCAL_PACKAGE_SOURCE),
                    (source_path, LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL),
            ):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write(text)

            proc = subprocess.run(
                (
                    EMACS_BIN,
                    "--batch",
                    "--eval", "(setq enable-local-variables :safe)",
                    "--eval", "(setq elisp-autofmt-cache-directory {:s})".format(
                        json.dumps(os.path.join(temp_dir, "cache")),
                    ),
                    "--load", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                    "--eval", "(setq elisp-autofmt-python-bin {:s})".format(json.dumps(wrapper)),
                    source_path,
                    "--eval", "(progn (elisp-autofmt-buffer) (elisp-autofmt-buffer))",
                ),
                check=False,
                capture_output=True,
                text=True,
            )
            with open(log_path, 'r', encoding='utf-8') as fh:
                runs = fh.read().split()

        self.assertEqual(proc.returncode, 0, 'emacs failed:\n{:s}'.format(proc.stderr))
        self.assertEqual(len(runs), 1)


class AdvisoryOutputFormats(unittest.TestCase):
    """Advisory output must not throw away a good result.

    Any ``stderr`` at all was read as failure, so a definitions file holding
    a hint the formatter does not know left the buffer unformatted on every
    save even though the formatter exited successfully.
    """

    # A valid entry the formatter warns about but can work around.
    UNKNOWN_HINT_DEFS = '{"functions": {"fixture-indent": ["macro", 1, "many", {"future-hint": 1, "indent": 1}]}}\n'

    def test_unknown_hint_still_formats(self) -> None:
        """A warning about a definition must not stop the format."""
        import json

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            cache_dir = os.path.join(temp_dir, "cache")
            os.makedirs(cache_dir, exist_ok=True)
            defs_name = "extra.json"
            with open(os.path.join(cache_dir, defs_name), 'w', encoding='utf-8') as fh:
                fh.write(self.UNKNOWN_HINT_DEFS)

            source_path = os.path.join(temp_dir, "main.el")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(LOCAL_PACKAGE_USER_HEAD)

            result, stderr, returncode = emacs_format_file(
                source_path,
                cache_dir,
                (
                    "--eval",
                    "(advice-add 'elisp-autofmt--cache-api-cache-update :filter-return"
                    " (lambda (r) (append r (list {:s}))))".format(json.dumps(defs_name)),
                ),
            )

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        # The warning was shown, and the definitions still applied.
        self.assertIn('unexpected hint', stderr)
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)


class AdvisoryGenerationOutput(unittest.TestCase):
    """Advisory output from a successful generation must not read as failure.

    The exit code already decides success, but any ``stderr`` from a
    generation that succeeded was labeled as error output, so a warning
    beside a good cache reported a working setup as broken.
    """

    # Writes a note to the `stderr` and runs the real Python unchanged.
    ADVISORY_WRAPPER = """\
#!/bin/sh
echo "advisory note" >&2
exec {python:s} "$@"
"""

    def test_advisory_output_not_an_error(self) -> None:
        """A successful generation's ``stderr`` must not be labeled an error."""
        if os.name != 'posix':
            self.skipTest('needs a POSIX shell')
        import sys

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            wrapper = os.path.join(temp_dir, "python-wrapper")
            with open(wrapper, 'w', encoding='utf-8') as fh:
                fh.write(self.ADVISORY_WRAPPER.format(python=sys.executable))
            os.chmod(wrapper, 0o755)

            source_path = os.path.join(temp_dir, "main.el")
            for filepath, text in (
                    (os.path.join(temp_dir, "fixture.el"), LOCAL_PACKAGE_SOURCE),
                    (source_path, LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL),
            ):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write(text)

            result, stderr, returncode = emacs_format_file(
                source_path,
                os.path.join(temp_dir, "cache"),
                ("--eval", '(setq elisp-autofmt-python-bin "{:s}")'.format(wrapper)),
            )

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertIn('advisory note', stderr)
        self.assertNotIn('error output', stderr)
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)


class TruncatedCacheRecovers(unittest.TestCase):
    """A cache left truncated must be regenerated, not reused forever.

    Freshness was decided by the modification time alone, so a file cut
    short by a crash read as up to date, failed to parse on every run, and
    nothing short of deleting it by hand recovered.
    """

    def test_truncated_cache_is_regenerated(self) -> None:
        """Formatting must work again after the cache is cut short."""
        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            source_path = os.path.join(temp_dir, "main.el")
            cache_dir = os.path.join(temp_dir, "cache")
            source = LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL
            for filepath, text in (
                    (os.path.join(temp_dir, "fixture.el"), LOCAL_PACKAGE_SOURCE),
                    (source_path, source),
            ):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write(text)

            result, stderr, returncode = emacs_format_file(source_path, cache_dir)
            self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
            self.assertIn(LOCAL_PACKAGE_FORMATTED, result)

            # Cut every cache short, the state a crashed write leaves behind.
            # Their modification times stay newer than the sources.
            for name in os.listdir(cache_dir):
                cache_path = os.path.join(cache_dir, name)
                with open(cache_path, 'r', encoding='utf-8') as fh:
                    text = fh.read()
                with open(cache_path, 'w', encoding='utf-8') as fh:
                    fh.write(text[:len(text) // 2])

            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(source)

            result, stderr, returncode = emacs_format_file(source_path, cache_dir)

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)


class CorruptCacheRecovers(unittest.TestCase):
    """A cache damaged in the middle must recover, not fail on every run.

    The completeness check reads only the tail, so a cache corrupted in the
    body with its closing braces intact passed as complete and fresh. It was
    never regenerated and every run failed parsing it, with deleting the
    file by hand the only way out.
    """

    def test_damaged_cache_is_regenerated(self) -> None:
        """The failing run must remove the damaged cache so the next recovers."""
        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            source_path = os.path.join(temp_dir, "main.el")
            cache_dir = os.path.join(temp_dir, "cache")
            source = LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL
            for filepath, text in (
                    (os.path.join(temp_dir, "fixture.el"), LOCAL_PACKAGE_SOURCE),
                    (source_path, source),
            ):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write(text)

            result, stderr, returncode = emacs_format_file(source_path, cache_dir)
            self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
            self.assertIn(LOCAL_PACKAGE_FORMATTED, result)

            # Damage the middle of the fixture's cache, keeping the tail the
            # completeness check reads. Its modification time stays newer
            # than the source, so nothing else regenerates it.
            cache_names = [n for n in os.listdir(cache_dir) if n.endswith('.external.json')]
            self.assertEqual(len(cache_names), 1)
            cache_path = os.path.join(cache_dir, cache_names[0])
            with open(cache_path, 'r', encoding='utf-8') as fh:
                text = fh.read()
            # A raw control character is invalid JSON inside and outside a
            # string alike, so this breaks the parse wherever it lands.
            with open(cache_path, 'w', encoding='utf-8') as fh:
                fh.write(text[:len(text) // 2] + '\x01' + text[len(text) // 2:])

            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(source)

            # This run fails to parse and removes the damaged cache.
            result, stderr, returncode = emacs_format_file(source_path, cache_dir)
            self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
            self.assertIn('JSON definition: error', stderr)
            self.assertNotIn(LOCAL_PACKAGE_FORMATTED, result)
            self.assertNotIn(cache_names[0], os.listdir(cache_dir))

            # The next run regenerates it and formats.
            result, stderr, returncode = emacs_format_file(source_path, cache_dir)

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)


class LocalPackagePathVanishes(unittest.TestCase):
    """A path that goes missing must keep using the cache it already has.

    Checking the path before the cache was consulted discarded a cache from
    an earlier run, so a renamed or briefly unavailable file re-indented the
    buffer against definitions it had on disk all along.
    """

    def test_removed_source_uses_previous_cache(self) -> None:
        """Deleting the source must not lose its definitions."""
        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            fixture_path = os.path.join(temp_dir, "fixture.el")
            source_path = os.path.join(temp_dir, "main.el")
            cache_dir = os.path.join(temp_dir, "cache")
            source = LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL

            for filepath, text in (
                    (fixture_path, LOCAL_PACKAGE_SOURCE),
                    (source_path, source),
            ):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write(text)

            result, stderr, returncode = emacs_format_file(source_path, cache_dir)
            self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
            self.assertIn(LOCAL_PACKAGE_FORMATTED, result)

            os.remove(fixture_path)
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(source)

            result, stderr, returncode = emacs_format_file(source_path, cache_dir)

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        # Still reported, using the old definitions is not a silent choice.
        self.assertIn('unable to find file', stderr)
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)


class LocalPackagePathParentRelative(unittest.TestCase):
    """A parent relative path must resolve to the parent directory.

    Only the leading "." was stripped, so "../fixture.el" became
    "./fixture.el" and resolved to the buffer's own directory. Generating
    its cache then failed and the entry was silently dropped - or a
    same-named file in the buffer's directory was used, with no message.
    """

    def test_parent_relative_path_formats(self) -> None:
        """The macro defined one directory up must still be found."""
        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            sub_dir = os.path.join(temp_dir, "sub")
            os.makedirs(sub_dir, exist_ok=True)

            source_path = os.path.join(sub_dir, "main.el")
            for filepath, text in (
                    (os.path.join(temp_dir, "fixture.el"), LOCAL_PACKAGE_SOURCE),
                    (source_path, LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL_PARENT),
            ):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write(text)

            result, stderr, returncode = emacs_format_file(
                source_path,
                # A directory that does not exist yet, so the cache is always cold.
                os.path.join(temp_dir, "cache"),
            )

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)


class DefinitionsOverrideOrder(unittest.TestCase):
    """User definitions must come after the built-ins so they win.

    The formatter reads the definition files in order with the last read
    winning, and the built-in definitions were emitted last, so a package
    or local file redefining a built-in name had its declared layout
    silently replaced by the built-in's.
    """

    def test_user_defs_follow_builtins(self) -> None:
        """The command line must order built-ins, overrides, then user files."""
        import re

        _result, stderr, returncode = format_with_fixture(
            LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL,
            ("--eval", "(setq elisp-autofmt-debug-extra-info t)"),
        )
        self.assertEqual(returncode, 0)
        match = re.search(r'--fmt-defs=(\S+)', stderr)
        self.assertIsNotNone(match, 'no --fmt-defs in:\n{:s}'.format(stderr))
        assert match is not None
        defs = match.group(1).split(os.pathsep)
        self.assertGreaterEqual(len(defs), 3)
        self.assertFalse(defs[0].endswith(('.overrides.json', '.external.json')))
        self.assertTrue(defs[1].endswith('.overrides.json'))
        self.assertTrue(defs[-1].endswith('.external.json'))


class LoadPackagesLocalNonString(unittest.TestCase):
    """A non-string entry must be reported instead of signaling.

    ``string-prefix-p`` ran before any type check, so a symbol - an easy mistake
    given the message implying non-string entries are tolerated - signaled
    ``wrong-type-argument`` and aborted the format.

    The file-local route is guarded by ``list-of-strings-p``, so this can only
    be reached by setting the variable directly.
    """

    def test_non_string_entry_still_formats(self) -> None:
        """A symbol beside a valid path must be skipped, not stop the format."""
        result, stderr, returncode = format_with_fixture(
            LOCAL_PACKAGE_USER_HEAD,
            ("--eval", '(setq-default elisp-autofmt-load-packages-local (list "./fixture.el" (quote pcase)))'),
        )
        self.assertEqual(returncode, 0)
        self.assertIn('skipping non-string feature reference', stderr)
        # The valid entry beside it was still used.
        self.assertIn(LOCAL_PACKAGE_FORMATTED, result)

    def test_non_list_value_still_formats(self) -> None:
        """A bare string instead of a list must be reported, not signal.

        Guarding the entries left the container unguarded, where `pop' signals
        and the error escapes `before-save-hook', so the file is never saved.
        """
        _result, stderr, returncode = format_with_fixture(
            LOCAL_PACKAGE_USER_HEAD,
            ("--eval", '(setq-default elisp-autofmt-load-packages-local "./fixture.el")'),
        )
        self.assertEqual(returncode, 0)
        self.assertIn('must be a list', stderr)
        self.assertNotIn('wrong-type-argument', stderr)

    def test_dotted_list_still_formats(self) -> None:
        """A dotted pair - a mis-quoted two-entry list - must not signal.

        ``listp`` is happy with any cons, so the guard passed the value on
        and the second `pop' signaled on the tail string.
        """
        _result, stderr, returncode = format_with_fixture(
            LOCAL_PACKAGE_USER_HEAD,
            ("--eval", '(setq-default elisp-autofmt-load-packages-local (cons "./fixture.el" "ert"))'),
        )
        self.assertEqual(returncode, 0)
        self.assertIn('must be a list', stderr)
        self.assertNotIn('wrong-type-argument', stderr)


class DiagnosticRepeats(unittest.TestCase):
    """A condition that stays put must report itself once, not on every format.

    The definitions are checked every time, so a mistyped path (or a package
    this Emacs never loads) filled the echo area on every save.
    """

    def test_missing_path_reports_once(self) -> None:
        """Two formats in one session must report the missing entry once."""
        import json

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            source_path = os.path.join(temp_dir, "main.el")
            for filepath, text in (
                    (os.path.join(temp_dir, "fixture.el"), LOCAL_PACKAGE_SOURCE),
                    (source_path, LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL_PARTIAL),
            ):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write(text)

            proc = subprocess.run(
                (
                    EMACS_BIN,
                    "--batch",
                    "--eval", "(setq enable-local-variables :safe)",
                    "--eval", "(setq elisp-autofmt-cache-directory {:s})".format(
                        json.dumps(os.path.join(temp_dir, "cache")),
                    ),
                    "--load", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                    source_path,
                    # Twice, the second is what used to repeat the message.
                    "--eval", "(progn (elisp-autofmt-buffer) (elisp-autofmt-buffer))",
                ),
                check=False,
                capture_output=True,
                text=True,
            )

        self.assertEqual(proc.returncode, 0, 'emacs failed:\n{:s}'.format(proc.stderr))
        self.assertEqual(proc.stderr.count('unable to find file'), 1)

    def test_generation_failure_reports_once(self) -> None:
        """A source that fails to parse must report its error once, not per format.

        A file being edited is unbalanced most of the time, and the whole
        Python trace-back was printed on every save.
        """
        import json

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            source_path = os.path.join(temp_dir, "main.el")
            for filepath, text in (
                    # Unbalanced, so `--gen-defs` fails every time it runs.
                    (os.path.join(temp_dir, "fixture.el"), LOCAL_PACKAGE_SOURCE + '(defmacro broken\n'),
                    (source_path, LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL),
            ):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write(text)

            proc = subprocess.run(
                (
                    EMACS_BIN,
                    "--batch",
                    "--eval", "(setq enable-local-variables :safe)",
                    "--eval", "(setq elisp-autofmt-cache-directory {:s})".format(
                        json.dumps(os.path.join(temp_dir, "cache")),
                    ),
                    "--load", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                    source_path,
                    "--eval", "(progn (elisp-autofmt-buffer) (elisp-autofmt-buffer))",
                ),
                check=False,
                capture_output=True,
                text=True,
            )

        self.assertEqual(proc.returncode, 0, 'emacs failed:\n{:s}'.format(proc.stderr))
        # Count the prefix, one trace-back holds the message itself twice
        # (the `raise` line it echoes, then the exception).
        self.assertIn('unbalanced S-expressions', proc.stderr)
        self.assertEqual(proc.stderr.count('elisp-autofmt: error output'), 1)
        self.assertEqual(proc.stderr.count('failed with exit code'), 1)

    def test_two_buffers_report_once_each(self) -> None:
        """Alternating saves of two buffers must not repeat their reports.

        The dedup remembered one previous run globally, so a save of any
        other buffer - which does not emit this buffer's diagnostics -
        cleared the memory between two saves of this one.
        """
        import json

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            # Two buffers, both with an entry that reports on every format.
            path_a = os.path.join(temp_dir, "a.el")
            path_b = os.path.join(temp_dir, "b.el")
            for source_path in (path_a, path_b):
                with open(source_path, 'w', encoding='utf-8') as fh:
                    fh.write(LOCAL_PACKAGE_USER_HEAD + LOCAL_PACKAGE_USER_TAIL_PARTIAL)
            with open(os.path.join(temp_dir, "fixture.el"), 'w', encoding='utf-8') as fh:
                fh.write(LOCAL_PACKAGE_SOURCE)

            proc = subprocess.run(
                (
                    EMACS_BIN,
                    "--batch",
                    "--eval", "(setq enable-local-variables :safe)",
                    "--eval", "(setq elisp-autofmt-cache-directory {:s})".format(
                        json.dumps(os.path.join(temp_dir, "cache")),
                    ),
                    "--load", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                    path_a, path_b,
                    # A, B, A, B - the interleaving that reset the dedup.
                    "--eval", (
                        "(dotimes (_ 2)"
                        " (dolist (name '(\"a.el\" \"b.el\"))"
                        " (with-current-buffer (get-file-buffer (expand-file-name name {:s}))"
                        " (elisp-autofmt-buffer))))"
                    ).format(json.dumps(temp_dir)),
                ),
                check=False,
                capture_output=True,
                text=True,
            )

        self.assertEqual(proc.returncode, 0, 'emacs failed:\n{:s}'.format(proc.stderr))
        # Once per buffer: the earlier save of the other buffer must
        # neither clear this buffer's memory nor stand in for its report.
        self.assertEqual(proc.stderr.count('unable to find file'), 2)

    def test_recurring_failure_reports_again(self) -> None:
        """A failure that stops and returns must be reported a second time.

        Remembering it for the whole session meant the buffer was formatted
        without those definitions from then on, with nothing said about it.

        Driven directly, the pipeline cannot reach it: a source that goes
        missing keeps formatting against the cache it already has, which is
        the point of the fallback, so nothing recurs there to report.
        """
        proc = subprocess.run(
            (
                EMACS_BIN,
                "--batch",
                "-Q",
                "-l", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                # Report, report again (quiet), a run without it, then it returns.
                "--eval", (
                    "(progn"
                    "(elisp-autofmt--message-once-begin)(elisp-autofmt--message-once \"failure\")"
                    "(elisp-autofmt--message-once-begin)(elisp-autofmt--message-once \"failure\")"
                    "(elisp-autofmt--message-once-begin)"
                    "(elisp-autofmt--message-once-begin)(elisp-autofmt--message-once \"failure\"))"
                ),
            ),
            check=True,
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.stderr.count('failure'), 2)


# The double space needs no definitions to collapse, so an unchanged result
# means formatting was skipped rather than that it ran and found nothing.
UNWRITABLE_SOURCE = """\
(defun a ()
  (list  1))
"""


class SignalDeathReported(unittest.TestCase):
    """A formatter killed outright must be reported, not pass silently.

    Killed, it writes no ``stderr``, which took the branch that says
    nothing - the save completed with the buffer unformatted and no sign
    anything had failed.
    """

    # Consumes the input, then dies the way the OOM killer kills: no
    # output, no exit code, only a signal.
    KILLED_WRAPPER = """\
#!/bin/sh
cat > /dev/null
kill -KILL $$
"""

    def test_killed_formatter_is_reported(self) -> None:
        """A format killed by a signal must name the failure."""
        if os.name != 'posix':
            self.skipTest('needs POSIX signals')

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            wrapper = os.path.join(temp_dir, "python-wrapper")
            with open(wrapper, 'w', encoding='utf-8') as fh:
                fh.write(self.KILLED_WRAPPER)
            os.chmod(wrapper, 0o755)

            source_path = os.path.join(temp_dir, "main.el")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(UNWRITABLE_SOURCE)

            result, stderr, returncode = emacs_format_file(
                source_path,
                os.path.join(temp_dir, "cache"),
                ("--eval", '(setq elisp-autofmt-python-bin "{:s}")'.format(wrapper)),
            )

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        # Left as it was, with the failure named.
        self.assertIn('no output', stderr)
        self.assertIn('list  1', result)


class UpgradeInvalidatesCache(unittest.TestCase):
    """A cache from before the installed elisp-autofmt must regenerate.

    Freshness only compared the cache against its own source, so a fix to
    what the generators write never reached a cache that already existed -
    it kept the old form until Emacs itself was upgraded or the cache was
    deleted by hand.
    """

    def test_older_cache_regenerates(self) -> None:
        """A cache dated before ``elisp-autofmt.el`` must be rewritten."""
        emacs_path = shutil.which(EMACS_BIN)
        self.assertIsNotNone(emacs_path)
        assert emacs_path is not None
        emacs_mtime = os.path.getmtime(os.path.realpath(emacs_path))
        el_mtime = os.path.getmtime(os.path.join(BASE_DIR, "elisp-autofmt.el"))
        if emacs_mtime + 2.0 >= el_mtime:
            # The date below must sit between the two for the old freshness
            # check (against the Emacs binary alone) to call the cache fresh.
            self.skipTest('elisp-autofmt.el is not newer than the Emacs binary')
        old = (emacs_mtime + el_mtime) / 2.0

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            source_path = os.path.join(temp_dir, "main.el")
            cache_dir = os.path.join(temp_dir, "cache")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(UNWRITABLE_SOURCE)

            result, stderr, returncode = emacs_format_file(source_path, cache_dir)
            self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))

            # Pre-date the built-in cache, the state an upgrade finds.
            for name in os.listdir(cache_dir):
                os.utime(os.path.join(cache_dir, name), (old, old))

            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(UNWRITABLE_SOURCE)
            result, stderr, returncode = emacs_format_file(source_path, cache_dir)

            rewritten = [
                name for name in os.listdir(cache_dir)
                if os.path.getmtime(os.path.join(cache_dir, name)) > old + 1.0
            ]

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertNotEqual(rewritten, [])


class CacheFileUnreadable(unittest.TestCase):
    """A cache that can be found but not read must not signal.

    ``file-attributes`` needs only the directory, so the completeness check
    went on to read the file itself and the ``file-error`` escaped
    ``before-save-hook``, aborting the save. Reading it as incomplete is the
    recovery: regenerating writes a readable file over the unreadable one.
    """

    def test_unreadable_cache_regenerates(self) -> None:
        """Formatting must rewrite an unreadable cache rather than signal."""
        if os.name != 'posix':
            self.skipTest('needs POSIX file permissions')
        if os.geteuid() == 0:
            self.skipTest('root ignores file permissions')

        # Not honoring `TEMP_LOCAL`, leaving unreadable files in a persistent
        # path is worse than losing the debug override for this one test.
        with tempfile.TemporaryDirectory() as temp_dir:
            source_path = os.path.join(temp_dir, "main.el")
            cache_dir = os.path.join(temp_dir, "cache")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(UNWRITABLE_SOURCE)

            result, stderr, returncode = emacs_format_file(source_path, cache_dir)
            self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))

            # Every cache unreadable, the state a writer with another
            # user's umask leaves behind on a shared cache directory.
            for name in os.listdir(cache_dir):
                os.chmod(os.path.join(cache_dir, name), 0o000)

            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(UNWRITABLE_SOURCE)

            result, stderr, returncode = emacs_format_file(source_path, cache_dir)

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertNotIn('Opening input file', stderr)
        self.assertIn('(list 1)', result)


class CacheDirectoryUnwritable(unittest.TestCase):
    """A cache that cannot be written must report, never signal.

    The built-in definitions are not optional, so the buffer is left alone
    rather than formatted as if they did not exist. What must not happen
    either way is an unhandled signal, which aborts the save.
    """

    def test_unwritable_cache_leaves_buffer(self) -> None:
        """A read-only cache directory must not signal or rewrite the buffer."""
        if os.name != 'posix':
            self.skipTest('needs POSIX directory permissions')
        if os.geteuid() == 0:
            self.skipTest('root ignores directory permissions')

        # Deliberately not honoring `TEMP_LOCAL` as the others do, a read-only
        # directory left behind in a persistent path is worse than losing the
        # debug override for this one test.
        with tempfile.TemporaryDirectory() as temp_dir:
            source_path = os.path.join(temp_dir, "main.el")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(UNWRITABLE_SOURCE)

            cache_dir = os.path.join(temp_dir, "cache")
            os.mkdir(cache_dir)
            os.chmod(cache_dir, 0o500)
            try:
                result, stderr, returncode = emacs_format_file(source_path, cache_dir)
            finally:
                # Let `TemporaryDirectory` clean up.
                os.chmod(cache_dir, 0o700)

        self.assertEqual(returncode, 0)
        # A cache name that was never written reached the formatter.
        self.assertNotIn('Traceback', stderr)
        # Formatting without the built-in definitions collapses lines that
        # depend on them, so the buffer is left as it was.
        self.assertEqual(result, UNWRITABLE_SOURCE)
        # Skipping the format is reported, the cause of it is only shown once.
        self.assertIn('not formatted', stderr)

    def test_uncreatable_cache_does_not_signal(self) -> None:
        """A cache directory that cannot be created must not signal.

        The test above pre-creates the directory, so it only covers the write
        failing. Creating it ran outside every handler, signaling out of
        ``before-save-hook`` with a backtrace and aborting the save.
        """
        if os.name != 'posix':
            self.skipTest('needs POSIX directory permissions')
        if os.geteuid() == 0:
            self.skipTest('root ignores directory permissions')

        # Deliberately not honoring `TEMP_LOCAL` as the others do, see above.
        with tempfile.TemporaryDirectory() as temp_dir:
            source_path = os.path.join(temp_dir, "main.el")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(UNWRITABLE_SOURCE)

            parent_dir = os.path.join(temp_dir, "read-only")
            os.mkdir(parent_dir)
            os.chmod(parent_dir, 0o500)
            try:
                _result, stderr, returncode = emacs_format_file(
                    source_path,
                    os.path.join(parent_dir, "cache"),
                )
            finally:
                # Let `TemporaryDirectory` clean up.
                os.chmod(parent_dir, 0o700)

        self.assertEqual(returncode, 0)
        self.assertNotIn('Traceback', stderr)
        # An unhandled signal prints the failing form, `message` output does not.
        self.assertNotIn('make-directory(', stderr)


# Two definitions, the stand-in formatter below only ever writes the first,
# so a result equal to the input means its output was rejected.
SIGNAL_SOURCE = """\
(defun a ()
  (list 1))
(defun b ()
  (list 2))
"""

# Writes a partial (but valid) result, then kills itself with SIGINT, whose
# signal number is 2 - the same number as the exit code meaning success.
SIGNAL_WRAPPER = """\
#!/bin/sh
printf '(defun a ()\\n  (list 1))\\n'
kill -INT $$
"""


class FormatterKilledBySignal(unittest.TestCase):
    """Output from a formatter killed by a signal must never be used.

    ``process-exit-status`` reports the signal number for a child killed by
    one, which collides with the ``--exit-code=2`` success sentinel, so a
    formatter killed with SIGINT had its partial output written over the
    whole buffer - and saved to disk from ``before-save-hook``.
    """

    def test_signal_killed_leaves_buffer(self) -> None:
        """A truncated result must be rejected, leaving the buffer alone."""
        if os.name != 'posix':
            self.skipTest('needs POSIX signals')
        import json

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            wrapper = os.path.join(temp_dir, "formatter-killed")
            with open(wrapper, 'w', encoding='utf-8') as fh:
                fh.write(SIGNAL_WRAPPER)
            os.chmod(wrapper, 0o755)

            source_path = os.path.join(temp_dir, "main.el")
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(SIGNAL_SOURCE)

            result, stderr, returncode = emacs_format_file(
                source_path,
                os.path.join(temp_dir, "cache"),
                ("--eval", "(setq elisp-autofmt-python-bin {:s})".format(json.dumps(wrapper))),
            )

        self.assertEqual(returncode, 0, 'emacs failed:\n{:s}'.format(stderr))
        self.assertEqual(result, SIGNAL_SOURCE)


# A name outside ASCII, which latin-1 can encode as a single byte that is
# not valid UTF-8, so the reader fails rather than reading the wrong name.
NON_ASCII_DEFS = '{"functions": {"héllo": ["macro", 1, 1, {}]}}\n'


class CacheWriteEncoding(unittest.TestCase):
    """The cache must be written as UTF-8 whatever Emacs prefers.

    The reader opens these as UTF-8. Taking the coding system from the
    session instead wrote whatever it preferred, so an Emacs configured with
    ``(prefer-coding-system 'latin-1)`` produced a cache the reader could not
    decode at all.
    """

    def test_non_ascii_name_writes_utf8(self) -> None:
        """A non-ASCII name must be written as UTF-8, not the preferred coding."""
        import json

        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_LOCAL:
                temp_dir = TEMP_LOCAL

            output = os.path.join(temp_dir, "unicode.json")
            subprocess.run(
                (
                    EMACS_BIN,
                    "--batch",
                    "-Q",
                    "-l", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                    # The `--eval` stays ASCII, only the write is affected.
                    "--eval", "(progn (prefer-coding-system 'latin-1) (with-temp-buffer (insert {:s}) (elisp-autofmt--cache-api-write-region-atomic {:s})))".format(
                        json.dumps(NON_ASCII_DEFS), json.dumps(output),
                    ),
                ),
                check=True,
                capture_output=True,
                text=True,
            )
            # Read the way the formatter does, which hard-codes UTF-8.
            with open(output, 'r', encoding='utf-8') as fh:
                data = json.load(fh)

        self.assertIn('héllo', data['functions'])


# Names needing escaping when written as JSON, `json.dumps` spells each of
# these the same way elisp does, so they double as the elisp literals below.
JSON_ESCAPE_CASES = ('plain', 'foo"bar', 'foo\\bar', 'foo\nbar', 'a\tb')

# The same names as they are written in elisp source, which is how the
# formatter sees them and therefore the key it looks each one up by.
JSON_ESCAPE_EXPECT = ('plain', 'foo\\"bar', 'foo\\\\bar', 'foo\\\nbar', 'a\\\tb')


class JsonStringEscaping(unittest.TestCase):
    """The Emacs side writer must escape names, as ``--gen-defs`` does.

    Only backslashes were escaped, so a symbol holding a quote wrote a broken
    string and the whole cache failed to parse when read back.

    The two writers must also agree on the spelling of an escaped name.
    Definitions are looked up by the text in the source, which is what
    ``--gen-defs`` writes, so a decoded name here never matched.
    """

    def test_names_round_trip(self) -> None:
        """Every name must survive being written and parsed back.

        Driving the writer rather than the escaping alone, so this fails on the
        invalid JSON it used to produce, not merely on a missing function.
        """
        import json

        # The writer emits one `"name": [...],` entry per call, drop the
        # trailing comma and wrap them to make a document to parse.
        proc = subprocess.run(
            (
                EMACS_BIN,
                "--batch",
                "-Q",
                "-l", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                "--eval", (
                    "(with-temp-buffer"
                    "(dolist (s (list {:s}))"
                    "(elisp-autofmt--cache-api-insert-function-to-file"
                    " (intern s) 'func (cons 0 0)))"
                    "(delete-region (max (point-min) (- (point) 2)) (max (point-min) (- (point) 1)))"
                    '(princ (concat "{{" (buffer-string) "}}")))'
                ).format(' '.join(json.dumps(s) for s in JSON_ESCAPE_CASES)),
            ),
            check=True,
            capture_output=True,
            text=True,
        )
        self.assertEqual(list(json.loads(proc.stdout)), list(JSON_ESCAPE_EXPECT))

    def test_indent_reference_matches_key(self) -> None:
        """An ``indent`` naming another symbol must use that symbol's key.

        The hint is resolved against the same table, so a decoded name here
        never matches - the same mismatch the keys themselves had.
        """
        import json

        name = "weird;name"
        proc = subprocess.run(
            (
                EMACS_BIN,
                "--batch",
                "-Q",
                "-l", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                "--eval", (
                    "(with-temp-buffer"
                    "(put 'user 'lisp-indent-function (intern {0:s}))"
                    "(elisp-autofmt--cache-api-insert-function-to-file 'user 'macro (cons 0 0))"
                    "(elisp-autofmt--cache-api-insert-function-to-file"
                    " (intern {0:s}) 'macro (cons 0 0))"
                    "(delete-region (max (point-min) (- (point) 2)) (max (point-min) (- (point) 1)))"
                    '(princ (concat "{{" (buffer-string) "}}")))'
                ).format(json.dumps(name)),
            ),
            check=True,
            capture_output=True,
            text=True,
        )
        functions = json.loads(proc.stdout)
        self.assertIn(functions['user'][3]['indent'], functions)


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
