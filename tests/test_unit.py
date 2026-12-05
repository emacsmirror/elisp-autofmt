#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later

import os
import subprocess
import sys
import tempfile
import unittest
import shutil

'''
bash -c 'while true; do inotifywait -e close_write ./elisp-autofmt.el ./elisp-autofmt.py ./tests/test_unit.py; tput clear; python tests/test_unit.py CompareFormatSingleExpr; done'
'''

# Un-comment to see full error messages.
# import unittest.util
# unittest.util._MAX_LENGTH = 1000000

# When investigating problems, set this
TEMP_DIR_OVERRIDE = ""

THIS_DIR = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__))))
BASE_DIR = os.path.normpath(os.path.join(THIS_DIR, '..'))

EMACS_BIN = "emacs"

# Fancy + useful delta output.
USE_DELTA_DIFF = shutil.which("delta") is not None


def emacs_elisp_autofmt_str_as_str(
        input_str: str,
        fill_column: int,
        style: str,
) -> tuple[str, bytes, bytes]:
    """
    Take a path and return a string representing the formatted text.
    """
    with tempfile.TemporaryDirectory() as temp_dir:
        if TEMP_DIR_OVERRIDE:
            os.makedirs(TEMP_DIR_OVERRIDE, exist_ok=True)
            temp_dir = TEMP_DIR_OVERRIDE

        filepath_temp = os.path.join(temp_dir, "elisp_autofmt_unit_test.el")
        with open(filepath_temp, 'w', encoding='utf-8') as fh:
            fh.write(input_str)
        cmd = (
            EMACS_BIN,
            "--batch",
            "-l", os.path.join(BASE_DIR, "elisp-autofmt.el"),
            filepath_temp,
            "--eval", (
                "(progn"
                # The extension is `.data`, so the mode needs to be activated.
                "(setq buffer-undo-list t)"
                "(setq-local fill-column " + str(fill_column) + ")"
                "(setq elisp-autofmt-style '" + style + ")"
                "(setq elisp-autofmt-debug-mode t)"
                "(elisp-autofmt-buffer)"
                "(write-region nil nil (buffer-file-name) nil 0))"
            ),
        )

        completed_proc = subprocess.run(cmd, check=True, capture_output=True)
        with open(filepath_temp, 'r', encoding='utf-8') as fh:
            return (fh.read(), completed_proc.stdout, completed_proc.stderr)


class ELispAutoFormat(unittest.TestCase):
    def compare(
            self, code_format: str,
            code_expect: str,
            stdout_expect: bytes = b'',
            stderr_expect: bytes = b'',
            fill_column: int = 79,
            style: str = 'fixed',
    ) -> None:
        self.maxDiff = None

        import difflib
        code_result, stdout, stderr = emacs_elisp_autofmt_str_as_str(code_format, fill_column, style)
        diff_output = "\n".join(
            difflib.unified_diff(
                code_expect.splitlines(),
                code_result.splitlines(),
                fromfile='expected.el',
                tofile='actual.el',
            )
        )

        if diff_output != "":
            if USE_DELTA_DIFF:
                completed_proc = subprocess.run(
                    ("delta", "--side-by-side"),
                    check=True,
                    capture_output=True,
                    input=diff_output.encode('utf-8'),
                )
                raise self.failureException(
                    "Unexpected difference:\n" + completed_proc.stdout.decode('utf-8'),
                )
            else:
                self.assertEqual("", diff_output)

        self.assertEqual(stdout, stdout_expect)

        if not stderr_expect and stderr:
            raise self.failureException(
                "Expected empty stderr:\n" + stderr.decode('utf-8'),
            )
        else:
            self.assertEqual(stderr, stderr_expect)


class CompareFormatNOP(ELispAutoFormat):

    def test_empty(self) -> None:
        self.compare(
            code_format="",
            code_expect="\n",
        )

    def test_empty_excess_newline(self) -> None:
        self.compare(
            code_format="\n\n\n\n",
            code_expect="\n\n",
        )


class CompareFormatEmpty(ELispAutoFormat):

    def test_sexpr(self) -> None:
        self.compare(
            code_format="()",
            code_expect="()\n",
        )

    def test_vector(self) -> None:
        self.compare(
            code_format="[]",
            code_expect="[]\n",
        )

    def test_string(self) -> None:
        self.compare(
            code_format="\"\"",
            code_expect="\"\"\n",
        )

    def test_comment(self) -> None:
        self.compare(
            code_format=";",
            code_expect=";\n",
        )


class CompareFormatSingle(ELispAutoFormat):

    def test_comment(self) -> None:
        self.compare(
            code_format=";; Test.",
            code_expect=";; Test.\n",
        )

    def test_sexpr(self) -> None:
        self.compare(
            code_format="(x)",
            code_expect="(x)\n",
        )

    def test_char(self) -> None:
        self.compare(
            code_format="?x",
            code_expect="?x\n",
        )

    def test_string(self) -> None:
        self.compare(
            code_format="\"x\"",
            code_expect="\"x\"\n",
        )


class CompareFormatSingleExpr(ELispAutoFormat):

    def test_if_simple(self) -> None:
        self.compare(
            code_format="(if t t t)",
            code_expect=(
                "(if t\n"
                "  t\n"
                "  t)\n"
            ))

    def test_apply_no_line_break(self) -> None:
        self.compare(
            code_format=";; Test\n(apply 'test 8)\n",
            code_expect=";; Test\n(apply 'test 8)\n",
        )

    def test_apply_line_break(self) -> None:
        self.compare(
            code_format="(defvar 'test 8)\n",
            code_expect=(
                "(defvar 'test\n"
                "  8)\n"
            ),
            fill_column=14,
        )

    def test_setq_multi(self) -> None:
        self.compare(
            code_format="(setq a b c d e f)\n",
            code_expect=("(setq\n"
                         "  a b\n"
                         "  c d\n"
                         "  e f)\n"),
        )

    def test_setq_single(self) -> None:
        self.compare(
            code_format="(setq a b)\n",
            code_expect=("(setq a b)\n"),
        )


class CompareLineWrap(ELispAutoFormat):

    def test_long_comment(self) -> None:
        self.compare(
            code_format=(
                "(when t\n"
                ";; This line exceeds the fill column and can't be broken.\n"
                "b)\n"
            ),
            code_expect=(
                "(when t\n"
                "  ;; This line exceeds the fill column and can't be broken.\n"
                "  b)\n"
            ),
            fill_column=14,
        )


class CompareFormatExpectError(ELispAutoFormat):

    def test_unbalanced_open(self) -> None:
        self.compare(
            code_format="(\n",
            code_expect="(\n",
            stderr_expect=(
                b'elisp-autofmt: error code 1, output\n'
                b'Error: unbalanced S-expressions at file-end, found 1 levels, expected 0\n'
                b'\n'
            ),
        )

    def test_unbalanced_close(self) -> None:
        self.compare(
            code_format=")\n",
            code_expect=")\n",
            stderr_expect=(
                b'elisp-autofmt: error code 1, output\n'
                b'Error: additional closing brackets, line 0\n'
                b'\n'
            ),
        )

    def test_unbalanced_types_parens(self) -> None:
        self.compare(
            code_format="(]\n",
            code_expect="(]\n",
            stderr_expect=(
                b'elisp-autofmt: error code 1, output\n'
                b'Error: closing bracket "]" line 0, unmatched bracket types, expected ")"\n'
                b'\n'
            ),
        )

    def test_unbalanced_types_vector(self) -> None:
        self.compare(
            code_format="[)\n",
            code_expect="[)\n",
            stderr_expect=(
                b'elisp-autofmt: error code 1, output\n'
                b'Error: closing bracket ")" line 0, unmatched bracket types, expected "]"\n'
                b'\n'
            ),
        )

    def test_unbalanced_quote(self) -> None:
        self.compare(
            code_format="\"\n",
            code_expect="\"\n",
            stderr_expect=(
                b'elisp-autofmt: error code 1, output\n'
                b'Error: unterminated string literal at line 1\n'
                b'\n'
            ),
        )


class CompareFormatNative(ELispAutoFormat):

    def test_if_simple(self) -> None:
        self.compare(
            code_format="(if a b c)\n",
            code_expect=(
                "(if a\n"
                "    b\n"
                "  c)\n"
            ),
            style='native',
        )

    def test_if_complex(self) -> None:
        self.compare(
            code_format="(if a (progn b c d) (progn e f g))\n",
            code_expect=(
                "(if a\n"
                "    (progn\n"
                "      b\n"
                "      c\n"
                "      d)\n"
                "  (progn\n"
                "    e\n"
                "    f\n"
                "    g))\n"
            ),
            style='native',
        )

    def test_while_multiline(self) -> None:
        self.compare(
            code_format="(while (progn a b c) (foo))\n",
            code_expect=(
                "(while (progn\n"
                "         a\n"
                "         b\n"
                "         c)\n"
                "  (foo))\n"
            ),
            style='native',
        )

    def test_while_multiline_with_comments(self) -> None:
        self.compare(
            code_format=("(while\n"
                         ";; A.\n"
                         "(progn a b c)\n"
                         ";; B.\n"
                         "(foo))\n"),
            code_expect=(
                "(while\n"
                "    ;; A.\n"
                "    (progn\n"
                "      a\n"
                "      b\n"
                "      c)\n"
                "  ;; B.\n"
                "  (foo))\n"
            ),
            style='native',
        )

    def test_defun_with_paired_args(self) -> None:
        self.compare(
            code_format=(
                "(defmacro with-plist-args (&rest args)\n"
                "  \"Example.\"\n"
                "  (declare\n"
                "    (indent 1)\n"
                "    (elisp-autofmt\n"
                "      (:break \"always\"\n"
                "       :args (((0) (:is-data t :group (0 2)))))))\n"
                "  args)\n"
                "(defun recomplete-with-callback (fn-symbol)\n"
                "  \"Example.\"\n"
                "  (with-plist-args\n"
                "   (id\n"
                "    fn-symbol\n"
                "    bind-count exec-count\n"
                "    bind-cache fn-cache\n"
                "    bind-result result\n"
                "    command-break-p #'recomplete--command-break-p)\n"
                "   (message \"test\")))\n"
            ),
            code_expect=(
                "(defmacro with-plist-args (&rest args)\n"
                "  \"Example.\"\n"
                "  (declare\n"
                "   (indent 1)\n"
                "   (elisp-autofmt (:break \"always\" :args (((0) (:is-data t :group (0 2)))))))\n"
                "  args)\n"
                "(defun recomplete-with-callback (fn-symbol)\n"
                "  \"Example.\"\n"
                "  (with-plist-args\n"
                "      (id fn-symbol\n"
                "       bind-count exec-count\n"
                "       bind-cache fn-cache\n"
                "       bind-result result\n"
                "       command-break-p #'recomplete--command-break-p)\n"
                "    (message \"test\")))\n"
            ),
            style='native',
        )

    def test_defun_with_paired_args_no_wrap(self) -> None:
        self.compare(
            code_format=(
                "(defmacro with-plist-args (&rest args)\n"
                "  \"Example.\"\n"
                "  (declare\n"
                "    (indent 1)\n"
                "    (elisp-autofmt\n"
                "      (:break \"always\"\n"
                "       :args (((0) (:is-data t :group (0 2)))))))\n"
                "  args)\n"
                "(defun recomplete-with-callback (fn-symbol)\n"
                "  \"Example.\"\n"
                "  (with-plist-args\n"
                "   (id\n"
                "    fn-symbol\n"
                "    bind-count exec-count)\n"
                "   (message \"test\")))\n"
            ),
            code_expect=(
                "(defmacro with-plist-args (&rest args)\n"
                "  \"Example.\"\n"
                "  (declare\n"
                "   (indent 1)\n"
                "   (elisp-autofmt (:break \"always\" :args (((0) (:is-data t :group (0 2)))))))\n"
                "  args)\n"
                "(defun recomplete-with-callback (fn-symbol)\n"
                "  \"Example.\"\n"
                "  (with-plist-args\n"
                "      (id fn-symbol bind-count exec-count)\n"
                "    (message \"test\")))\n"
            ),
            style='native',
        )

    def test_and_multiline(self) -> None:
        self.compare(
            code_format="(and a b c d e f g)\n",
            code_expect=(
                "(and a\n"
                "     b\n"
                "     c\n"
                "     d\n"
                "     e\n"
                "     f\n"
                "     g)\n"
            ),
            fill_column=14,
            style='native',
        )


class CompareStdinStdout(unittest.TestCase):
    """Regression tests that drive ``elisp-autofmt.py`` directly via ``--stdin --stdout``."""

    @staticmethod
    def _run(code: str, *extra_args: str) -> tuple[str, str, int]:
        cmd = (
            sys.executable,
            os.path.join(BASE_DIR, 'elisp-autofmt.py'),
            *extra_args,
            '--stdin',
            '--stdout',
        )
        proc = subprocess.run(cmd, input=code, capture_output=True, text=True)
        return proc.stdout, proc.stderr, proc.returncode

    def test_comment_ending_in_format(self) -> None:
        """A comment ending exactly with the word ``format`` must not be mistaken
        for a ``format:`` / ``format-next-line:`` directive, and must not crash
        with an ``IndexError`` indexing past the end of the comment."""
        stdout, stderr, returncode = self._run(';; format\n(a b)\n')
        self.assertEqual(stderr, '')
        self.assertEqual(returncode, 0)
        self.assertEqual(stdout, ';; format\n(a b)\n')

    def test_int_flags_require_value(self) -> None:
        """Int-valued flags must reject a bare flag cleanly. When declared
        ``nargs='?'`` without a ``const``, passing the flag with no value yielded
        ``None`` and later crashed with a ``TypeError`` (``--exit-code`` instead
        silently became ``sys.exit(None)``, i.e. exit 0). A value is now required,
        so argparse errors with exit code 2 rather than crashing or silently
        succeeding."""
        for flag in ('--fmt-fill-column', '--fmt-empty-lines', '--parallel-jobs', '--exit-code'):
            stdout, stderr, returncode = self._run('(a b)\n', flag)
            self.assertEqual(returncode, 2, 'flag {:s} did not error cleanly'.format(flag))
            self.assertIn('expected one argument', stderr)
            self.assertEqual(stdout, '')

    def test_diff_range_last_char(self) -> None:
        """With --use-diff-range, a change confined to the final character (here a
        trailing space replaced by a newline) must be reported as a diff range,
        not as "no change" (``(-1 . -1)``). The replacement range ``(3 . 5)``
        covers the source's trailing ``) `` which becomes ``)\\n``."""
        stdout, stderr, returncode = self._run('(a) ', '--use-diff-range')
        self.assertEqual(stderr, '')
        self.assertEqual(returncode, 0)
        self.assertEqual(stdout, '(3 . 5)\n)\n')

    def test_line_range_parallel_jobs(self) -> None:
        """With ``--fmt-line-range``, a locked node outside the range must indent
        from column zero, with and without multi-processing. Multi-processing wrote
        each group of top-level nodes with one write context, so the locked
        ``(setq ...)`` inherited the column left after ``(a)``, indenting ``2)``
        by 9 spaces instead of 6."""
        for parallel_jobs in ('1', '-1'):
            stdout, stderr, returncode = self._run(
                '(a)\n(setq y\n 2)\n',
                '--fmt-line-range=1:1',
                '--parallel-jobs=' + parallel_jobs,
            )
            self.assertEqual(stderr, '')
            self.assertEqual(returncode, 0)
            self.assertEqual(
                stdout, '(a)\n(setq y\n      2)\n',
                'unexpected output with --parallel-jobs={:s}'.format(parallel_jobs),
            )

    def test_relaxed_wrap_last_keyword(self) -> None:
        """Wrapping each argument (as for a macro with an indent) must wrap a keyword
        that's the only argument, as any other argument. The first argument was
        tested as following the last node, so when that was a keyword, the first
        argument was kept on the line as its value."""
        stdout, stderr, returncode = self._run(
            '(defmacro foo (&rest a)\n'
            '  (declare (indent 0))\n'
            '  nil)\n'
            '(foo :k)\n'
            '(foo b)\n'
        )
        self.assertEqual(stderr, '')
        self.assertEqual(returncode, 0)
        self.assertEqual(
            stdout,
            '(defmacro foo (&rest a) (declare (indent 0)) nil)\n'
            '(foo\n'
            '  :k)\n'
            '(foo\n'
            '  b)\n',
        )

    def test_empty_lines_after_first_element(self) -> None:
        """``--fmt-empty-lines`` must limit the blank lines directly after the first
        element of a list or a file, which were kept as they were."""
        for code, code_expect in (
                ('(foo\n\n\n\n bar)\n', '(foo\n\n bar)\n'),
                ('(a)\n\n\n\n(b)\n', '(a)\n\n(b)\n'),
        ):
            stdout, stderr, returncode = self._run(code, '--fmt-empty-lines=1')
            self.assertEqual(stderr, '')
            self.assertEqual(returncode, 0)
            self.assertEqual(stdout, code_expect)

    def test_hash_first_line_not_shebang(self) -> None:
        """Only ``#!`` starts a shebang. A first line starting with any other ``#``
        was kept unparsed, so a hash table spanning lines failed on its closing
        brackets."""
        stdout, stderr, returncode = self._run('#s(hash-table data\n  (a 1))\n(a  b)\n')
        self.assertEqual(stderr, '')
        self.assertEqual(returncode, 0)
        self.assertEqual(stdout, '#s(hash-table data (a 1))\n(a b)\n')

        # A shebang is still kept as it is.
        stdout, stderr, returncode = self._run('#!/usr/bin/env emacs\n(a  b)\n')
        self.assertEqual(stderr, '')
        self.assertEqual(returncode, 0)
        self.assertEqual(stdout, '#!/usr/bin/env emacs\n(a b)\n')


class QuotedLists(unittest.TestCase):
    """A quoted list is data, so its first symbol must not be given the layout of
    a function call, even when the list looks like code."""

    # Long enough to be wrapped, the format string is kept on the first line of a call.
    _CALL = '(message "%S %S" argument-a argument-b)'
    _CALL_AS_CODE = '(message "%S %S"\n'
    _CALL_AS_DATA = '(message\n'

    def _format(self, code: str, style: str, *, use_defs: bool = True) -> str:
        import json
        # The type & hints are significant, the overrides declare `let` & `setq` as functions.
        functions = {
            'let': ['func', 1, 'many', {'indent': 1, 'break': 'always'}],
            'message': ['func', 1, 'many', {}],
            'progn': ['special', 0, 'unevalled', {'indent': 0}],
            'setq': ['func', 2, 'many', {'break': 'multi', 'break_point': 'overflow', 'group': [1, 2]}],
        }
        with tempfile.TemporaryDirectory() as temp_dir:
            defs_name = 'defs.json'
            with open(os.path.join(temp_dir, defs_name), 'w', encoding='utf-8') as fh:
                json.dump({'functions': functions if use_defs else {}}, fh)
            stdout, stderr, returncode = CompareStdinStdout._run(
                code,
                '--fmt-defs-dir', temp_dir,
                '--fmt-defs', defs_name,
                '--fmt-style', style,
                '--fmt-fill-column=30',
            )
        self.assertEqual(stderr, '')
        self.assertEqual(returncode, 0)
        return stdout

    def _assert_call_layout(self, code: str, layout: str) -> None:
        for style in ('fixed', 'native'):
            with self.subTest(code=code, style=style):
                self.assertIn(layout, self._format(code, style))

    def test_symbols(self) -> None:
        """The symbols of a quoted list must all be wrapped at the same level,
        even when the first is the name of a function with required arguments."""
        code = "(foo '(message argument-a argument-b argument-c))\n"
        self.assertEqual(
            self._format(code, 'fixed'),
            '(foo\n'
            "  '\n"
            '  (message\n'
            '    argument-a\n'
            '    argument-b\n'
            '    argument-c))\n',
        )
        self.assertEqual(
            self._format(code, 'native'),
            '(foo\n'
            " '(message\n"
            '   argument-a\n'
            '   argument-b\n'
            '   argument-c))\n',
        )

    def test_symbols_from_special_form(self) -> None:
        """A special form is otherwise always wrapped, this must not be the case for
        a quoted list of symbols that happens to start with one."""
        code = "(memq a '(progn b c))\n"
        for style in ('fixed', 'native'):
            with self.subTest(style=style):
                self.assertEqual(self._format(code, style), code)

    def test_symbols_from_local_macro(self) -> None:
        """As with functions, the required arguments of a macro must not be kept on
        the first line of a quoted list of symbols."""
        code = (
            '(defmacro my-macro (a) a)\n'
            "(foo '(my-macro argument-a argument-b))\n"
        )
        self.assertEqual(
            self._format(code, 'fixed'),
            '(defmacro my-macro (a) a)\n'
            '(foo\n'
            "  '\n"
            '  (my-macro\n'
            '    argument-a\n'
            '    argument-b))\n',
        )

    def test_nested_list(self) -> None:
        """Lists within a quoted list are data too."""
        self._assert_call_layout("(foo '(a " + self._CALL + '))\n', self._CALL_AS_DATA)

    def test_function_quote(self) -> None:
        """``#'`` quotes a function, it doesn't make a list data."""
        self._assert_call_layout("(foo #'" + self._CALL + ')\n', self._CALL_AS_CODE)

    def test_quoted_hash(self) -> None:
        """Quoting applies through a prefix that contains a hash, so the list is data."""
        for prefix in ("'#s", "'#1=", "'#'"):
            self._assert_call_layout('(foo ' + prefix + self._CALL + ')\n', self._CALL_AS_DATA)

    def test_last_quote_is_used(self) -> None:
        """The quote closest to the list decides if it's data when there are multiple."""
        for prefix, layout in (
                (",'", self._CALL_AS_DATA),
                ("',", self._CALL_AS_CODE),
                (",#'", self._CALL_AS_CODE),
        ):
            self._assert_call_layout('(foo `' + prefix + self._CALL + ')\n', layout)

    def test_code(self) -> None:
        """Quoted text that looks like code is still data, the definitions of the
        functions, macros & special forms in it must not impact its layout."""
        for code in (
                '(let ((a 1) (b 2)) (bar a b))',
                '(setq argument-a 1 argument-b 2)',
                '(progn ' + self._CALL + ')',
        ):
            code_quoted = "(foo '" + code + ')\n'
            code_unquoted = '(foo ' + code + ')\n'
            for style in ('fixed', 'native'):
                with self.subTest(code=code, style=style):
                    self.assertEqual(
                        self._format(code_quoted, style),
                        self._format(code_quoted, style, use_defs=False),
                    )
                    # Ensure the definitions are significant when this isn't quoted,
                    # otherwise the comparison above would always succeed.
                    self.assertNotEqual(
                        self._format(code_unquoted, style),
                        self._format(code_unquoted, style, use_defs=False),
                    )

    def test_call_within_unquote(self) -> None:
        """Un-quoting within a quoted list (from inside a back-quote) is evaluated,
        so it must be formatted as code."""
        for prefix in (',', ',@'):
            self._assert_call_layout("(foo `(b '(a " + prefix + self._CALL + ')))\n', self._CALL_AS_CODE)


class SymbolPrefix(unittest.TestCase):
    """Some symbols are a prefix of the list or string after them (quotes, ``#s``, ``#&3`` .. etc).
    Emacs fails to read some of these when they're separated, however symbols which are separate
    arguments must not be connected."""

    # Each of these must be kept exactly as it is.
    _LISTS = (
        "(a '(b) c)",
        "(a #'(lambda (b) c) d)",
        '(a `(b ,(c) d) e)',
        '(a `(b ,@(c) d) e)',
        "(a `(b ',@(c) d) e)",
        "(a '[b] c)",
        '(a #s(b c) d)',
        "(a '#s(b c) d)",
        '(a `(b ,#s(c d) ,@#s(e f)) g)',
        '(a #("b" 0 1 (c d)) e)',
        "(a '#(\"b\" 0 1 (c d)) e)",
        '(a #[(b) "c" [] 1] d)',
        "(a '#[(b) \"c\" [] 1] d)",
        '(a #1=(b) #1#)',
        '(a #1=[b] #1#)',
        "(a #1='(b) #1#)",
        "(a '#1=#s(b c) '#1#)",
    )
    _STRINGS = (
        "(a '\"b\" c)",
        '(a `(b ,"c" d) e)',
        '(a `(b ,@"c" d) e)',
        '(a #1="b" #1#)',
        '(a #&3"b" c)',
        "(a '#&3\"b\" c)",
        '(a `(b ,#&3"c" ,@#&3"d") e)',
        '(a #1=#&3"b" #1#)',
        '#&3"b"',
    )
    _SEPARATE = (
        '(logand #xff (ash a 8))',
        '(logand #24r1k (ash a 8))',
        "(a '#xff (b))",
        '(a #b1 [b])',
        '(a #o7 "b")',
        '(a #:b (c))',
        '(a #:b "c")',
        '(a #1=b (c) #1#)',
        '(a b (c))',
        '(a @ (b))',
        "(a '@ (b))",
        '(a @ "b")',
        '(a "b" (c))',
        "(a '\"b\" \"c\" (d))",
    )

    def _format(self, code: str, style: str, *extra_args: str) -> str:
        # There is too little to format for multi-processing to be worthwhile.
        stdout, stderr, returncode = CompareStdinStdout._run(
            code, '--fmt-style', style, '--parallel-jobs=-1', *extra_args,
        )
        self.assertEqual(stderr, '')
        self.assertEqual(returncode, 0)
        return stdout

    def _assert_format(self, code_data: list[tuple[str, str, str]], *extra_args: str) -> None:
        """Format all items of ``code_data`` at once: ``(code, expect_fixed, expect_native)``."""
        code, expect_fixed, expect_native = ('\n'.join(items) + '\n' for items in zip(*code_data, strict=True))
        for style, code_expect in (('fixed', expect_fixed), ('native', expect_native)):
            with self.subTest(style=style):
                self.assertEqual(self._format(code, style, *extra_args), code_expect)
                # Formatting the result must not change it.
                self.assertEqual(self._format(code_expect, style, *extra_args), code_expect)

    def test_unchanged(self) -> None:
        """Connected symbols must stay connected & separate arguments must stay separate."""
        self._assert_format([
            (code, code, code) for code in (
                *self._LISTS,
                *self._STRINGS,
                *self._SEPARATE,
                # A char-table, not read by Emacs as it would need to be much longer.
                '(a #^[b c] d)',
                # Not part of Emacs's syntax, some macros use this.
                '(a #foo(b (c)) d)',
            )
        ])

    def test_wrapped_quoted_list(self) -> None:
        """Wrapping must keep the quote with the list, on the line above for the fixed style."""
        self._assert_format(
            [
                (
                    '(a ' + quote + '(b c) d)',
                    '(a\n  ' + quote + '\n  (b\n    c)\n  d)',
                    '(a\n ' + quote + '(b\n' + (' ' * (len(quote) + 2)) + 'c)\n d)',
                ) for quote in ("'", '`', ',', ',@', "#'", "',@")
            ],
            '--fmt-fill-column=1',
        )

    def test_wrapped_list(self) -> None:
        """Wrapping must keep the prefix on the line of the list, only a quote may be
        on its own line (for the fixed style)."""
        self._assert_format(
            [
                (
                    '(a ' + prefix + '(b c) d)',
                    '(a\n  ' + prefix + '(b\n    c)\n  d)',
                    '(a\n ' + prefix + '(b\n' + (' ' * (len(prefix) + 2)) + 'c)\n d)',
                ) for prefix in ('#s', "'#s", ',#s', ',@#s', '#', "'#", '#1=', "'#1=#s", '#foo')
            ],
            '--fmt-fill-column=1',
        )

    def test_wrapped_string(self) -> None:
        """Wrapping must keep the prefix on the line of the string."""
        self._assert_format(
            [
                (
                    '(a ' + prefix + string + ' d)',
                    '(a\n  ' + prefix + string + '\n  d)',
                    '(a\n ' + prefix + string + '\n d)',
                )
                for prefix in ("'", ',', ',@', '`', '#1=', '#&3', "'#&3", '#1=#&3')
                for string in ('"b"', '"b\nc"', '"\nb"', '""')
            ],
            '--fmt-fill-column=1',
        )

    def test_separate_quote(self) -> None:
        """A quote always applies to what follows it, so white-space after it is removed."""
        self._assert_format([
            ('(a ' + quote + space + text + ' c)', '(a ' + quote + text + ' c)', '(a ' + quote + text + ' c)')
            for quote in ("'", '`', ',', ',@', "#'")
            for space in (' ', '\n', ' \n  ')
            for text in ('(b)', '"b"')
        ])

    def test_comment_after_quote(self) -> None:
        """A quote can't be connected with text after a comment."""
        self._assert_format([
            (
                "(a ' ; Comment.\n " + text + ')',
                "(a\n  ' ; Comment.\n  " + text + ')',
                "(a\n ' ; Comment.\n " + text + ')',
            ) for text in ('(b)', '"b"')
        ])

    def test_not_a_prefix(self) -> None:
        """What follows these is a separate argument, even when nothing separates them."""
        self._assert_format([
            (code, code_expect, code_expect) for code, code_expect in (
                # A string with a prefix.
                ('(#&3"a"(b))', '(#&3"a" (b))'),
                ('(a #&3"b"#&3"c")', '(a #&3"b" #&3"c")'),
                ('#&3"a"(b)', '#&3"a"\n(b)'),
                # Symbols.
                ('(a b(c))', '(a b (c))'),
                ('(a b"c")', '(a b "c")'),
                ("(a 'b(c))", "(a 'b (c))"),
                ("(a #'b(c))", "(a #'b (c))"),
                ('(a ?b(c))', '(a ?b (c))'),
                ('(a @(b))', '(a @ (b))'),
                ('(a @"b")', '(a @ "b")'),
            )
        ])

    def test_string_prefix_width(self) -> None:
        """The prefix of a string counts towards the fill-column."""
        code = '(aaa #&3"b")'
        self._assert_format([(code, code, code)], '--fmt-fill-column={:d}'.format(len(code)))
        self._assert_format(
            [(code, '(aaa\n  #&3"b")', '(aaa\n #&3"b")')],
            '--fmt-fill-column={:d}'.format(len(code) - 1),
        )

    def test_string_prefix_column(self) -> None:
        """The lines of a list that isn't formatted are aligned with its opening bracket,
        taking the prefix of a string before it into account."""
        self.assertEqual(
            self._format('\'(a #&3"b" (c\nd))\n', 'native', '--fmt-quoted=0'),
            '\'(a #&3"b" (c\n'
            '            d))\n',
        )

    def test_unformatted_quoted(self) -> None:
        """A quoted list isn't formatted with ``--fmt-quoted=0``,
        this must include lists where the prefix doesn't end with the quote."""
        for prefix in ("'", "'#s"):
            self.assertEqual(
                self._format('(a ' + prefix + '(b\nc d))\n', 'native', '--fmt-quoted=0'),
                '(a\n ' + prefix + '(b\n' + (' ' * (len(prefix) + 2)) + 'c d))\n',
            )

    def test_unformatted_quoted_nested(self) -> None:
        """A line break in a list within a quoted list is kept with ``--fmt-quoted=0``,
        this must not fail for the fixed style."""
        for prefix, code_expect in (
                ("'", "(a\n  '\n  ((b\n     c)))\n"),
                ("'#s", "(a\n  '#s((b\n        c)))\n"),
        ):
            with self.subTest(prefix=prefix):
                self.assertEqual(
                    self._format('(a ' + prefix + '((b\nc)))\n', 'fixed', '--fmt-quoted=0'),
                    code_expect,
                )

    def test_read_by_emacs(self) -> None:
        """Emacs must read the same data from the code before & after formatting it."""
        code = '\n'.join((*self._LISTS, *self._STRINGS, *self._SEPARATE)) + '\n'
        code_all = [code]
        for style in ('fixed', 'native'):
            for extra_args in (
                    # Use multi-processing here so it's tested too.
                    ('--fmt-fill-column=80', '--parallel-jobs=2'),
                    ('--fmt-fill-column=1',),
                    ('--fmt-fill-column=1', '--fmt-quoted=0'),
            ):
                code_all.append(self._format(code, style, *extra_args))

        with tempfile.TemporaryDirectory() as temp_dir:
            filepaths = [os.path.join(temp_dir, '{:d}.el'.format(i)) for i in range(len(code_all))]
            for filepath, code in zip(filepaths, code_all, strict=True):
                with open(filepath, 'w', encoding='utf-8') as fh:
                    fh.write(code)

            # Write a line for each file, it's an error if any of them can't be read.
            proc = subprocess.run(
                (
                    EMACS_BIN, '-Q', '--batch', '--eval',
                    '(dolist (filepath command-line-args-left)'
                    ' (with-temp-buffer'
                    '  (insert-file-contents filepath)'
                    '  (let ((print-circle t) (print-escape-newlines t) (result nil))'
                    '   (while (progn (skip-chars-forward " \\n") (null (eobp)))'
                    '    (push (read (current-buffer)) result))'
                    '   (princ (format "%S\\n" (nreverse result))))))',
                    *filepaths,
                ),
                capture_output=True,
                text=True,
            )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        result_source, *result_formatted = proc.stdout.splitlines()
        self.assertEqual(len(result_formatted), len(code_all) - 1)
        for result in result_formatted:
            self.assertEqual(result, result_source)


class CompareFileInPlace(unittest.TestCase):
    """Regression tests that format a real file in place. Unlike ``--stdin`` (which
    uses universal-newline translation), the file path is read with an untranslated
    newline, so any ``\\r`` reaches the parser."""

    # The platform line-ending elisp-autofmt writes (see `format_file`).
    _NL = b'\r\n' if os.name == 'nt' else b'\n'

    @staticmethod
    def _format_file(content: bytes) -> tuple[bytes, str, int]:
        with tempfile.TemporaryDirectory() as temp_dir:
            filepath = os.path.join(temp_dir, 'crlf_test.el')
            with open(filepath, 'wb') as fh:
                fh.write(content)
            cmd = (
                sys.executable,
                os.path.join(BASE_DIR, 'elisp-autofmt.py'),
                '--quiet',
                filepath,
            )
            proc = subprocess.run(cmd, capture_output=True, text=True)
            with open(filepath, 'rb') as fh:
                return fh.read(), proc.stderr, proc.returncode

    def test_crlf_not_corrupted(self) -> None:
        """A CRLF file must not gain stray ``\\r`` standalone symbols; line endings
        outside strings are normalised to the platform newline."""
        result, stderr, returncode = self._format_file(b'(a b)\r\n(c d)\r\n')
        self.assertEqual(stderr, '')
        self.assertEqual(returncode, 0)
        self.assertEqual(result, b'(a b)' + self._NL + b'(c d)' + self._NL)

    def test_crlf_comment_not_corrupted(self) -> None:
        """A CRLF comment must not keep a trailing ``\\r`` nor emit a stray symbol."""
        result, stderr, returncode = self._format_file(b';; hi\r\n(a)\r\n')
        self.assertEqual(stderr, '')
        self.assertEqual(returncode, 0)
        self.assertEqual(result, b';; hi' + self._NL + b'(a)' + self._NL)

    def test_cr_inside_string_preserved(self) -> None:
        """A literal carriage return inside a string literal must round-trip
        byte-for-byte (the string-reading loop must not treat ``\\r`` specially),
        while the CRLF line ending outside the string is normalised."""
        result, stderr, returncode = self._format_file(b'(foo "bar\rbaz")\r\n')
        self.assertEqual(stderr, '')
        self.assertEqual(returncode, 0)
        self.assertEqual(result, b'(foo "bar\rbaz")' + self._NL)


# The middle definition is mis-indented, the two either side are already
# canonical, so the whole file formats to `NARROW_EXPECT_BUFFER`.
NARROW_SOURCE_BUFFER = """\
(defun keep-me-before ()
  (list 1))
(defun target ()
  (list  1  2))
(defun keep-me-after ()
  (list 3))
"""

NARROW_EXPECT_BUFFER = """\
(defun keep-me-before ()
  (list 1))
(defun target ()
  (list 1 2))
(defun keep-me-after ()
  (list 3))
"""

# All three mis-indented, so the region test can tell which one was formatted.
NARROW_SOURCE_REGION = """\
(defun one ()
  (list  1))
(defun two ()
  (list  2))
(defun three ()
  (list  3))
"""

# Only `two` is in the formatted region, the others keep their extra space.
NARROW_EXPECT_REGION = """\
(defun one ()
  (list  1))
(defun two ()
  (list 2))
(defun three ()
  (list  3))
"""


class NarrowedBuffer(unittest.TestCase):
    """Formatting must not destroy text outside a narrowing restriction.

    The formatted result is written back over the whole buffer, so the buffer
    has to be sent widened. Sending only the accessible portion left the
    replacement spanning text that was never formatted, deleting it.
    """

    @staticmethod
    def _run(
            source: str,
            narrow_lines: tuple[int, int],
            action: str,
            undo: bool,
            region_lines: tuple[int, int] = (0, 0),
    ) -> tuple[str, str]:
        """Narrow to NARROW_LINES (zero based, end exclusive) then evaluate ACTION."""
        with tempfile.TemporaryDirectory() as temp_dir:
            if TEMP_DIR_OVERRIDE:
                os.makedirs(TEMP_DIR_OVERRIDE, exist_ok=True)
                temp_dir = TEMP_DIR_OVERRIDE

            filepath = os.path.join(temp_dir, 'narrow_test.el')
            with open(filepath, 'w', encoding='utf-8') as fh:
                fh.write(source)

            cmd = (
                EMACS_BIN,
                "--batch",
                "-l", os.path.join(BASE_DIR, "elisp-autofmt.el"),
                filepath,
                "--eval", (
                    "(progn"
                    "(setq buffer-undo-list {:s})"
                    # Definitions make no difference here, skip generating the cache.
                    "(setq elisp-autofmt-use-function-defs nil)"
                    # Resolve the positions before narrowing so they are absolute.
                    "(let ((pos (lambda (line)"
                    "(save-excursion (goto-char (point-min)) (forward-line line) (point)))))"
                    "(let ((narrow-beg (funcall pos {:d})) (narrow-end (funcall pos {:d}))"
                    "(region-beg (funcall pos {:d})) (region-end (funcall pos {:d})))"
                    "(narrow-to-region narrow-beg narrow-end)"
                    "{:s}"
                    "(widen)"
                    "(write-region nil nil (buffer-file-name) nil 0))))"
                ).format(
                    # An undo list of t disables undo, taking the `erase-buffer` path.
                    'nil' if undo else 't',
                    narrow_lines[0], narrow_lines[1],
                    region_lines[0], region_lines[1],
                    action,
                ),
            )
            # Not `check`, a failure is reported by the `stderr` assertion.
            proc = subprocess.run(cmd, check=False, capture_output=True, text=True)
            with open(filepath, 'r', encoding='utf-8') as fh:
                return fh.read(), proc.stderr

    def test_buffer_undo_disabled(self) -> None:
        """The ``erase-buffer`` path must not drop text outside the restriction."""
        result, stderr = self._run(
            NARROW_SOURCE_BUFFER, (2, 4), '(elisp-autofmt-buffer)', undo=False,
        )
        self.assertEqual(stderr, '')
        self.assertEqual(result, NARROW_EXPECT_BUFFER)

    def test_buffer_undo_enabled(self) -> None:
        """The ``replace-region-contents`` path must not drop it either."""
        result, stderr = self._run(
            NARROW_SOURCE_BUFFER, (2, 4), '(elisp-autofmt-buffer)', undo=True,
        )
        self.assertEqual(stderr, '')
        self.assertEqual(result, NARROW_EXPECT_BUFFER)

    def test_region_line_range(self) -> None:
        """Region lines index into the widened buffer, not the restriction.

        Narrowed to the last two definitions and formatting only the middle one,
        line numbers counted from the restriction instead of the start of the
        buffer select the wrong lines, formatting a definition the caller did
        not ask for.
        """
        result, stderr = self._run(
            NARROW_SOURCE_REGION, (2, 6), '(elisp-autofmt-region region-beg region-end)',
            undo=True, region_lines=(2, 4),
        )
        self.assertEqual(stderr, '')
        self.assertEqual(result, NARROW_EXPECT_REGION)


def gen_defs(source: str) -> dict[str, object]:
    """Run ``--gen-defs`` over SOURCE, returning its "functions" table."""
    import json
    with tempfile.TemporaryDirectory() as temp_dir:
        source_path = os.path.join(temp_dir, 'fixture.el')
        with open(source_path, 'w', encoding='utf-8') as fh:
            fh.write(source)
        output_path = os.path.join(temp_dir, 'fixture.json')
        subprocess.check_call((
            sys.executable,
            os.path.join(BASE_DIR, 'elisp-autofmt.py'),
            '--gen-defs',
            source_path,
            output_path,
        ))
        with open(output_path, 'r', encoding='utf-8') as fh:
            data = json.load(fh)
    assert isinstance(data, dict)
    functions = data['functions']
    assert isinstance(functions, dict)
    return functions


class GenDefsNullHints(unittest.TestCase):
    """Regression tests for the hints of a definition that declares none.

    Two generators write definitions and they spell this case differently:
    ``--gen-defs`` (used for files that can't be loaded into Emacs) writes ``null``,
    the Emacs side cache writes ``{}``. Both mean "no hints" so the reader must
    accept either.
    """

    # A definition with no `declare` and one with `(declare (indent 1))`.
    _SOURCE_DEFS = (
        ';;; fixture.el --- Fixture -*- lexical-binding: t -*-\n'
        '(defun fixture-plain (a b)\n'
        '  "Doc."\n'
        '  (list a b))\n'
        '(defmacro fixture-indent (spec &rest body)\n'
        '  "Doc."\n'
        '  (declare (indent 1))\n'
        '  `(progn ,spec ,@body))\n'
        "(provide 'fixture)\n"
    )

    # Uses the macro above, the body only indents by 2 when the hint is known.
    _SOURCE_USING_MACRO = (
        '(defun user ()\n'
        '  (fixture-indent ((a 1))\n'
        '    (fixture-plain a a)))\n'
    )

    @staticmethod
    def _format_with_defs(source: str, functions: dict[str, object]) -> tuple[str, str]:
        """Format SOURCE using FUNCTIONS as its definitions, returning the text & ``stderr``."""
        import json
        with tempfile.TemporaryDirectory() as temp_dir:
            defs_name = 'defs.json'
            with open(os.path.join(temp_dir, defs_name), 'w', encoding='utf-8') as fh:
                json.dump({'functions': functions}, fh)
            source_path = os.path.join(temp_dir, 'input.el')
            with open(source_path, 'w', encoding='utf-8') as fh:
                fh.write(source)
            proc = subprocess.run(
                (
                    sys.executable,
                    os.path.join(BASE_DIR, 'elisp-autofmt.py'),
                    '--fmt-defs-dir', temp_dir,
                    '--fmt-defs', defs_name,
                    '--quiet',
                    source_path,
                ),
                capture_output=True,
                text=True,
                check=True,
            )
            with open(source_path, 'r', encoding='utf-8') as fh:
                return fh.read(), proc.stderr

    def test_gen_defs_writes_null(self) -> None:
        """Pin the spelling ``--gen-defs`` uses for a definition without hints.
        Switching the writer to ``{}`` is fine, but must be a deliberate edit here
        rather than a silent divergence from the Emacs side cache."""
        functions = gen_defs(self._SOURCE_DEFS)
        self.assertEqual(functions['fixture-plain'], ['func', 2, 2, None])
        self.assertEqual(functions['fixture-indent'], ['macro', 1, 'many', {'indent': 1}])

    def test_null_hints_accepted(self) -> None:
        """Null hints must be read as "no hints", not rejected. Validation used to
        warn ``expected a dict, got 'NoneType'`` for every such definition, and any
        ``stderr`` makes ``elisp-autofmt.el`` treat the run as a failure, leaving
        the buffer unformatted while still reporting success."""
        def functions_for(hints_plain: object, hints_indent: object) -> dict[str, object]:
            return {
                'fixture-plain': ['func', 0, 0, hints_plain],
                'fixture-indent': ['macro', 1, 'many', hints_indent],
            }

        result_null, stderr_null = self._format_with_defs(
            self._SOURCE_USING_MACRO, functions_for(None, {'indent': 1}))
        self.assertEqual(stderr_null, '')
        result_dict, stderr_dict = self._format_with_defs(
            self._SOURCE_USING_MACRO, functions_for({}, {'indent': 1}))
        self.assertEqual(stderr_dict, '')
        self.assertEqual(result_null, result_dict)

        # Dropping the `indent` hint changes the result, so the comparison above
        # is not between two runs that both ignored the definitions.
        result_no_hint, _stderr = self._format_with_defs(
            self._SOURCE_USING_MACRO, functions_for(None, None))
        self.assertNotEqual(result_null, result_no_hint)


class GenDefsSymbolEscaping(unittest.TestCase):
    """Regression tests for symbol names that need escaping when written as JSON.

    An elisp symbol may contain almost anything once escaped with a backslash.
    Interpolating the name into the output raw wrote invalid JSON, which the
    reader then rejected, leaving the buffer unformatted.
    """

    # `\;` is a semicolon in the name, `\"` a double quote.
    _SOURCE_DEFS = (
        ';;; fixture.el --- Fixture -*- lexical-binding: t -*-\n'
        '(defun fixture\\;semi (a)\n'
        '  "Doc."\n'
        '  (list a))\n'
        '(defun fixture\\"quote (a)\n'
        '  "Doc."\n'
        '  (list a))\n'
        "(provide 'fixture)\n"
    )

    def test_escaped_symbols_round_trip(self) -> None:
        """Both names must survive being written and read back."""
        # Invalid JSON fails to parse in `gen_defs` before reaching these.
        functions = gen_defs(self._SOURCE_DEFS)
        self.assertIn('fixture\\;semi', functions)
        self.assertIn('fixture\\"quote', functions)


class DiffRangeCalc(unittest.TestCase):
    """Direct tests for ``diff_range_calc`` (the range used by ``--use-diff-range``)."""

    def test_diff_range_calc(self) -> None:
        """Equal-length inputs whose only difference is the final character must be
        reported as a diff range, not as identical (``('', -1, -1)``). The
        prefix-scan loop ends on the last index both when it completes and when it
        breaks there, so the "complete match" test must key off an explicit
        mismatch flag. Genuine no-change and length-changing edits still behave."""
        import importlib.util
        spec = importlib.util.spec_from_file_location('elisp_autofmt', os.path.join(BASE_DIR, 'elisp-autofmt.py'))
        assert spec is not None and spec.loader is not None
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)

        # Difference confined to the final index (the regressed case).
        self.assertNotEqual(mod.diff_range_calc('ab', 'ac'), ('', -1, -1))
        # Genuinely identical buffers are still reported as "no change".
        self.assertEqual(mod.diff_range_calc('abc', 'abc'), ('', -1, -1))
        # Length-changing edits are unaffected.
        self.assertNotEqual(mod.diff_range_calc('abc', 'abcd'), ('', -1, -1))
        self.assertNotEqual(mod.diff_range_calc('abcd', 'abc'), ('', -1, -1))


class ParseLocalDefs(unittest.TestCase):
    """Direct tests for ``parse_local_defs`` argument-arity extraction."""

    @staticmethod
    def _arity(src: str) -> tuple[str, int, object, object]:
        import importlib.util
        import io
        spec = importlib.util.spec_from_file_location('elisp_autofmt', os.path.join(BASE_DIR, 'elisp-autofmt.py'))
        assert spec is not None and spec.loader is not None
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)

        _, root = mod.parse_file(io.StringIO(src))
        defs = mod.FmtDefs(fn_arity={})
        mod.parse_local_defs(defs, root)
        return defs.fn_arity['my-macro']

    def test_rest_after_optional(self) -> None:
        """A ``&rest`` following ``&optional`` must still mark the arity maximum as
        ``'many'``. The inner loop counting optional arguments must stop at
        ``&rest`` instead of counting it (and the rest-arg) as ordinary optional
        arguments, which would otherwise yield a finite maximum."""
        symbol_type, nargs_min, nargs_max, _hints = self._arity(
            '(defmacro my-macro (a &optional b &rest body) nil)\n')
        self.assertEqual(symbol_type, 'macro')
        self.assertEqual(nargs_min, 1)
        self.assertEqual(nargs_max, 'many')

    def test_rest_only(self) -> None:
        """A plain ``&rest`` (no preceding ``&optional``) keeps yielding ``'many'``."""
        _symbol_type, nargs_min, nargs_max, _hints = self._arity(
            '(defmacro my-macro (a &rest body) nil)\n')
        self.assertEqual(nargs_min, 1)
        self.assertEqual(nargs_max, 'many')

    def test_required_only(self) -> None:
        """Arguments without ``&optional`` or ``&rest`` are all required, so their
        number must be both the minimum & maximum. Arguments were only counted up
        to one of these, so none were counted."""
        symbol_type, nargs_min, nargs_max, _hints = self._arity(
            '(defmacro my-macro (a b) nil)\n')
        self.assertEqual(symbol_type, 'macro')
        self.assertEqual(nargs_min, 2)
        self.assertEqual(nargs_max, 2)

    def test_defadvice_not_a_definition(self) -> None:
        """A ``defadvice`` advises a function without defining it, so it must not
        replace the function's definition (from the same file or elsewhere) with
        one taking no arguments."""
        symbol_type, nargs_min, nargs_max, _hints = self._arity(
            '(defmacro my-macro (a &rest body) nil)\n'
            '(defadvice my-macro (around my-advice activate) ad-do-it)\n')
        self.assertEqual(symbol_type, 'macro')
        self.assertEqual(nargs_min, 1)
        self.assertEqual(nargs_max, 'many')

        # Definitions generated for a file advising a function from elsewhere
        # would replace its definition for the files that load them.
        self.assertNotIn('when', gen_defs('(defadvice when (around my-advice activate) ad-do-it)\n'))


class CompareDeclareWithJSON(unittest.TestCase):
    """Validate that (declare (elisp-autofmt ...)) round-trips to the same hints as JSON."""

    @staticmethod
    def _python_to_sexp(obj: object) -> str:
        """Convert a Python value to an Elisp S-expression string."""
        if obj is True:
            return 't'
        if obj is None or obj is False:
            return 'nil'
        if isinstance(obj, int):
            return str(obj)
        if isinstance(obj, str):
            return '"{:s}"'.format(obj)
        if isinstance(obj, dict):
            parts = []
            for key, val in obj.items():
                elisp_key = ':' + key.replace('_', '-')
                parts.append(elisp_key)
                parts.append(CompareDeclareWithJSON._python_to_sexp(val))
            return '(' + ' '.join(parts) + ')'
        if isinstance(obj, list):
            return '(' + ' '.join(CompareDeclareWithJSON._python_to_sexp(item) for item in obj) + ')'
        raise ValueError('unsupported type: {!r}'.format(type(obj)))

    def test_overrides_roundtrip(self) -> None:
        """For each JSON override with hints, build an elisp declare form,
        parse it back, and verify the hints match."""
        import importlib.util
        import json
        import io

        spec = importlib.util.spec_from_file_location('elisp_autofmt', os.path.join(BASE_DIR, 'elisp-autofmt.py'))
        assert spec is not None and spec.loader is not None
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)

        json_path = os.path.join(BASE_DIR, 'elisp-autofmt.overrides.json')
        with open(json_path, 'r', encoding='utf-8') as fh:
            overrides = json.load(fh)['functions']

        # Hints that are handled by standard declare (indent, doc-string),
        # not by elisp-autofmt declare. Skip these for the round-trip.
        standard_keys = {'indent', 'doc-string'}

        for name, entry in overrides.items():
            # Skip aliases (string references).
            if isinstance(entry, str):
                continue

            symbol_type, nargs_min, nargs_max, hints = entry
            if not hints:
                continue

            # Extract only non-standard hints for the elisp-autofmt declare.
            fmt_hints = {k: v for k, v in hints.items() if k not in standard_keys}
            if not fmt_hints:
                continue

            # Build standard declare properties.
            declare_parts = []
            if 'indent' in hints:
                indent_val = hints['indent']
                if isinstance(indent_val, int):
                    declare_parts.append('(indent {:d})'.format(indent_val))
                else:
                    declare_parts.append('(indent {:s})'.format(indent_val))
            if 'doc-string' in hints:
                declare_parts.append('(doc-string {:d})'.format(hints['doc-string']))

            # Build elisp-autofmt declare.
            sexp_str = self._python_to_sexp(fmt_hints)
            declare_parts.append('(elisp-autofmt {:s})'.format(sexp_str))

            # Build a minimal defmacro.
            elisp = '(defmacro {name:s} (&rest args) "X." (declare {decl:s}) args)\n'.format(
                name=name,
                decl=' '.join(declare_parts),
            )

            # Parse and extract hints.
            _, root = mod.parse_file(io.StringIO(elisp))
            defs = mod.FmtDefs(fn_arity={})
            mod.parse_local_defs(defs, root)

            self.assertIn(name, defs.fn_arity, 'Failed to parse {:s}'.format(name))
            _, _, _, parsed_hints = defs.fn_arity[name]

            self.assertEqual(
                parsed_hints, hints,
                'Hints mismatch for {:s}.\nElISP: {:s}\nParsed: {!r}\nExpected: {!r}'.format(
                    name, elisp, parsed_hints, hints,
                ),
            )


if __name__ == '__main__':
    program = unittest.main(exit=False)
    sys.exit(0 if program.result.wasSuccessful() else 1)
