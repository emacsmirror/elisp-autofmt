#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later

'''
Source for ``elisp-autofmt.overrides.json``.

Run via ``make overrides`` to regenerate the JSON.

Range convention: ``[start, end]`` with exclusive end.
- ``[0]`` single index 0.
- ``[0, None]`` from index 0 to end.
- ``[0, -1]`` all but last.
- ``[-1]`` last only.
- ``[1, 3]`` indices 1, 2.
'''

# ruff: noqa: E501

DATA = {
    "functions": {

        "function": ["func", 1, 1, {}],
        "lambda": ["macro", 1, "many", {"indent": "defun", "break": "multi"}],

        "eval-when-compile": ["macro", 0, "many", {"break": "always", "indent": 0}],
        "if": ["macro", 1, "many", {"break": "always", "indent": 2}],

        "defalias": ["func", 2, 3, {"doc-string": 3, "indent": "defun"}],

        "defcustom": ["macro", 2, "many", {"break_point": "overflow", "doc-string": 3, "indent": "defun"}],
        "defface": "defcustom",

        "defgroup": ["macro", 2, "many", {"doc-string": 3, "indent": "defun"}],
        "define-minor-mode": ["macro", 2, "many", {"break": "always", "doc-string": 2, "indent": "defun"}],
        "define-globalized-minor-mode": ["macro", 1, "many", {"break": "always", "doc-string": 3, "indent": "defun"}],

        "defvar": ["special", 2, "unevalled", {"break_point": "overflow", "doc-string": 3, "indent": "defun"}],
        "defconst": "defvar",
        "defvar-local": ["macro", 2, "many", {"break_point": "overflow", "doc-string": 3, "indent": 2}],
        "defvaralias": ["macro", 2, 3, {"break_point": "overflow"}],
        "interactive": ["macro", 2, "many", {"break_point": "overflow"}],
        "throw": ["macro", 2, 2, {"break_point": "overflow"}],

        "and": ["macro", 1, "many", {}],
        "max": "and",
        "min": "and",
        "or": "and",

        "*": ["macro", 2, "many", {}],
        "+": "*",
        "-": "*",
        "%": "*",
        "/": "*",
        "1+": "*",
        "1-": "*",

        # Let and variants (also captures `-let` and `-when-let` defined by dash).
        #
        # A new line for each body of the let-statement.
        # Only wrap with multiple declarations.
        #
        # The `is_data` assignment prevents wrapping symbols as if they are function calls.
        # This applies to:
        #    (let
        #      ((symbol
        #         (function X Y Z)
        #         result)))
        # In this case it's incorrect to wrap `symbol` as if it is a function with two arguments.
        # Instead, the first argument should be considered "data".
        #
        # Fixed style: all binding children get newlines, first body form gets a newline.
        # Native style: first binding stays on the same line as `(`, rest get newlines.
        "let": ["func", 1, "many", {
            "indent": 1,
            "break": "always",
            "args": [
                [
                    [0],
                    {
                        "if": [">=", "children_count", 2],
                        "children": [
                            [[0, None], {"newline": True, "is_data": True}],
                        ],
                    },
                ],
                [
                    [1],
                    {"newline": True}],
            ],
            "args_native": [
                [
                    [0],
                    {
                        "if": [">=", "children_count", 2],
                        "children": [
                            [[0, None], {"is_data": True}],
                            [[1, None], {"newline": True}],
                        ],
                    },
                ],
            ],
        }],
        "and-let": "let",
        "and-let*": "let",
        "cl-letf": "let",
        "cl-letf*": "let",
        "let*": "let",
        "letrec": "let",
        "pcase-let": "let",
        "pcase-let*": "let",
        "when-let": "let",
        "when-let*": "let",

        # Same as `let`, with `indent: 2`.
        "if-let": ["func", 1, "many", {
            "indent": 2,
            "break": "always",
            "args": [
                [
                    [0],
                    {
                        "if": [">=", "children_count", 2],
                        "children": [
                            [[0, None], {"newline": True, "is_data": True}],
                        ],
                    },
                ],
            ],
            "args_native": [
                [
                    [0],
                    {
                        "if": [">=", "children_count", 2],
                        "children": [
                            [[0, None], {"is_data": True, }],
                            [[1, None], {"newline": True, }],
                        ],
                    },
                ],
            ],
        }],
        "if-let*": "if-let",

        # Cond.
        #
        # Each clause is treated as data (not a function call) and placed on its own line.
        # Within each clause, the body (from child 1 onward) gets a newline
        # and wrapping when there are multiple arguments.
        #
        # This applies to:
        #    (cond
        #      (symbol
        #        (function X Y Z)
        #        result))
        # Without `is_data`, `symbol` would be incorrectly wrapped as a function call.
        "cond": [
            "func", 0, "many", {
                "args": [
                    [
                        [0, None],
                        {
                            "newline": True,
                            "is_data": True,
                            "break": "multi",
                            "children": [
                                [[1], {"newline": True}],
                            ],
                        },
                    ],
                ],
            },
        ],
        "cond*": "cond",

        # Pcase.
        #
        # Arg 0 is the value expression.
        # Clauses (from arg 1 onward) are treated as data.
        # Within each clause, the body (from child 1 onward) gets a newline
        # and wrapping when there are 3 or more children.
        #
        # This applies to:
        #    (pcase var
        #      (symbol x))
        # Without `is_data`, `symbol` would be incorrectly wrapped as a function call.
        "pcase": ["func", 1, "many", {
            "indent": 1, "break": "always",
            "args": [
                [
                    [1, None],
                    {
                        "is_data": True,
                    },
                ],
                [
                    [1, None],
                    {
                        "if": [">=", "children_count", 3],
                        "break": "multi",
                        "children": [
                            [[1], {"newline": True}],
                        ],
                    },
                ],
            ],
        }],

        # Condition-case.
        #
        # Args 0 and 1 are the variable and body-form.
        # Handler clauses (from arg 2 onward) are treated as data and placed on their own lines.
        # Within each handler, the body (from child 1 onward) gets a newline
        # and wrapping when there are multiple arguments.
        #
        # This applies to:
        #    (condition-case err
        #        (progn
        #          result)
        #      (error
        #        result))
        # Without `is_data`, `error` would be incorrectly wrapped as a function call.
        "condition-case": ["special", 1, "many", {
            "indent": 2, "break": "always",
            "args": [[[2, None], {"newline": True, "is_data": True, "break": "multi", "children": [[[1], {"newline": True}]]}]],
        }],
        "condition-case-unless-debug": "condition-case",

        "unwind-protect": ["special", 0, "unevalled", {"break": "always", "indent": 1}],

        "save-excursion": ["macro", 0, "many", {"break": "multi", "indent": 0}],
        "save-match-data": "save-excursion",
        "save-restriction": "save-excursion",
        "save-window-excursion": "save-excursion",

        "setq": ["func", 2, "many", {"break": "multi", "break_point": "overflow", "group": [1, 2]}],
        "fset": "setq",
        "setf": "setq",
        "setopt": "setq",
        "setq-default": "setq",
        "setq-local": "setq",

        "defun": ["macro", 2, "many", {"doc-string": 3, "indent": 2, "break": "always", "break_point": "overflow"}],
        "cl-defmethod": "defun",
        "defadvice": "defun",
        "defmacro": "defun",
        "defsubst": "defun",
        "ert-deftest": "defun",
        "iter-defun": "defun",

    },
}

if __name__ == '__main__':
    import json
    import os
    import sys

    output_path = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'elisp-autofmt.overrides.json')
    with open(output_path, 'w', encoding='utf-8') as fh:
        json.dump(DATA, fh, indent=2)
        fh.write('\n')

    print('{:s} ({:d} entries)'.format(output_path, len(DATA['functions'])), file=sys.stderr)
