;;; split-join-test.el --- Tests for split-join -*- lexical-binding: t; -*-

;;; Commentary:

;; Comprehensive multi-language ERT test suite for `split-join'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'js)
(require 'python)
(require 'cc-mode)
(require 'split-join)

(defmacro split-join-test--with-buffer (mode content cursor-marker &rest body)
  "Run BODY in a temp buffer in MODE with CONTENT.
CURSOR-MARKER is a substring in CONTENT; point is placed at its start
and the marker is removed."
  (declare (indent 3))
  `(with-temp-buffer
     (insert ,content)
     (,mode)
     (setq-local indent-tabs-mode nil)
     (goto-char (point-min))
     (when ,cursor-marker
       (unless (search-forward ,cursor-marker nil t)
         (ert-fail (format "Cursor marker %S not found" ,cursor-marker)))
       (replace-match "" t t))
     ,@body))

(define-derived-mode split-join-test-lua-mode prog-mode "Lua"
  "Minimal Lua-like major mode for testing."
  (setq-local comment-start "-- "
              comment-end ""
              indent-tabs-mode nil
              standard-indent 2)
  (modify-syntax-entry ?- ". 12" (syntax-table))
  (modify-syntax-entry ?\n ">" (syntax-table)))

(define-derived-mode split-join-test-nix-mode prog-mode "Nix"
  "Minimal Nix-like major mode for testing."
  (setq-local comment-start "# "
              comment-end ""
              indent-tabs-mode nil
              standard-indent 2)
  (modify-syntax-entry ?# "<" (syntax-table))
  (modify-syntax-entry ?\n ">" (syntax-table)))

;;; Core mechanics

(ert-deftest split-join-basic-toggle-roundtrip ()
  (let ((split-join-use-mode-alist nil)
        (split-join-indent-offset 2))
    (split-join-test--with-buffer fundamental-mode "foo(|a, b, c)" "|"
      (split-join-toggle)
      (should (equal (buffer-string) "foo(\n  a,\n  b,\n  c\n)"))
      (split-join-toggle)
      (should (equal (buffer-string) "foo(a, b, c)")))
    ;; Respects `indent-tabs-mode' when non-nil.
    (split-join-test--with-buffer fundamental-mode "foo(|a, b)" "|"
      (setq-local indent-tabs-mode t)
      (split-join-split)
      (should (equal (buffer-string) "foo(\n\ta,\n\tb\n)")))))

(ert-deftest split-join-empty-brackets-noop ()
  (let ((split-join-use-mode-alist nil)
        (split-join-indent-offset 2))
    (dolist (text '("foo(|)" "foo(|   )" "arr[|]" "obj{| }"))
      (split-join-test--with-buffer fundamental-mode text "|"
        (let ((before (buffer-string)))
          (split-join-split)
          (should (equal (buffer-string) before)))))
    ;; Joining empty multiline brackets collapses cleanly to ().
    (split-join-test--with-buffer fundamental-mode "foo(\n|  \n)" "|"
      (split-join-join)
      (should (equal (buffer-string) "foo()")))))

(ert-deftest split-join-nested-and-angle-brackets ()
  (let ((split-join-use-mode-alist nil)
        (split-join-indent-offset 2))
    (split-join-test--with-buffer prog-mode
        "foo(|a, bar(1, 2), [3, 4], c)" "|"
      (split-join-toggle)
      (should (equal (buffer-string)
                     "foo(\n  a,\n  bar(1, 2),\n  [3, 4],\n  c\n)")))
    ;; Angle brackets in split-join-brackets: `<' comparison must not swallow `,',
    ;; while balanced `Map<string, number>' stays intact.
    (let ((split-join-brackets '((?\( . ?\)) (?\[ . ?\]) (?\{ . ?\}) (?< . ?>)))
          (split-join-exclude-pairs '((?\( . ?\)) (?\[ . ?\]) (?\{ . ?\}) (?< . ?>))))
      (split-join-test--with-buffer prog-mode "foo(|a < b, c)" "|"
        (split-join-split)
        (should (equal (buffer-string) "foo(\n  a < b,\n  c\n)")))
      (split-join-test--with-buffer prog-mode "fn(|x: Map<string, number>, y)" "|"
        (split-join-split)
        (should (equal (buffer-string)
                       "fn(\n  x: Map<string, number>,\n  y\n)"))))))

(ert-deftest split-join-strings-and-comments ()
  (let ((split-join-use-mode-alist nil)
        (split-join-indent-offset 2))
    ;; Commas and parens inside strings are ignored when point is in code.
    (split-join-test--with-buffer python-mode
        "foo(|\"a, b\", \"c)\", d)" "|"
      (split-join-split)
      (should (equal (buffer-string)
                     "foo(\n  \"a, b\",\n  \"c)\",\n  d\n)")))
    ;; Point inside a plain string falls back to surrounding code brackets.
    (split-join-test--with-buffer python-mode
        "foo(\"he|llo\", b)" "|"
      (split-join-split)
      (should (equal (buffer-string)
                     "foo(\n  \"hello\",\n  b\n)")))
    ;; Point inside a comment splits inside the comment and preserves `# '.
    (split-join-test--with-buffer python-mode
        "  # foo(|a, b, c)" "|"
      (split-join-toggle)
      (should (equal (buffer-string)
                     "  # foo(\n  #   a,\n  #   b,\n  #   c\n  # )"))
      (split-join-toggle)
      (should (equal (buffer-string) "  # foo(a, b, c)")))
    ;; Joining across a line comment in code must error to avoid swallowing code.
    (split-join-test--with-buffer python-mode
        "foo(\n  |a, # keep me\n  b\n)" "|"
      (should-error (split-join-join) :type 'user-error))))

(ert-deftest split-join-explicit-region-and-atomic-undo ()
  (let ((split-join-use-mode-alist nil)
        (split-join-indent-offset 2))
    (split-join-test--with-buffer fundamental-mode "foo(a, b, c)" nil
      (setq buffer-undo-list nil)
      (undo-boundary)
      (split-join-split (cons 4 12))
      (should (equal (buffer-string) "foo(\n  a,\n  b,\n  c\n)"))
      (undo-boundary)
      (undo)
      (should (equal (buffer-string) "foo(a, b, c)")))))

;;; Emacs Lisp / Lisp recipe

(ert-deftest split-join-lang-lisp ()
  ;; Function call keeps head + 1st arg on line 1, aligns rest under 1st arg.
  (split-join-test--with-buffer emacs-lisp-mode "(foo |a b c)" "|"
    (split-join-toggle)
    (should (equal (buffer-string) "(foo a\n     b\n     c)"))
    (split-join-toggle)
    (should (equal (buffer-string) "(foo a b c)")))
  ;; defun keeps head + name + arglist on line 1.
  (split-join-test--with-buffer emacs-lisp-mode "(defun |add (a b) (+ a b))" "|"
    (split-join-split)
    (should (equal (buffer-string) "(defun add (a b)\n  (+ a b))")))
  ;; setq keeps VAR VAL pairs together.
  (split-join-test--with-buffer emacs-lisp-mode "(setq |a 1 b 2 c 3)" "|"
    (split-join-split)
    (should (equal (buffer-string) "(setq a 1\n      b 2\n      c 3)")))
  ;; Keyword plist keeps :key val pairs together (even with leading space).
  (split-join-test--with-buffer emacs-lisp-mode "( |:a 1 :b 2 :c 3)" "|"
    (split-join-split)
    (should (equal (buffer-string) "( :a 1\n  :b 2\n  :c 3)")))
  ;; Quoted list and vector break from element 0.
  (split-join-test--with-buffer emacs-lisp-mode "'(|a b c)" "|"
    (split-join-split)
    (should (equal (buffer-string) "'(a\n  b\n  c)")))
  (split-join-test--with-buffer emacs-lisp-mode "[|1 2 3]" "|"
    (split-join-split)
    (should (equal (buffer-string) "[1\n 2\n 3]")))
  ;; Single-argument call has nothing to split.
  (split-join-test--with-buffer emacs-lisp-mode "(foo |a)" "|"
    (split-join-split)
    (should (equal (buffer-string) "(foo a)"))))

;;; JavaScript / TypeScript recipe

(ert-deftest split-join-lang-js ()
  (let ((js-indent-level 2)
        (indent-tabs-mode nil))
    ;; Without tree-sitter: object splits cleanly and joins with { ... } padding.
    (split-join-test--with-buffer js-mode "const o = {|a: 1, b: 2};" "|"
      (split-join-toggle)
      (should (equal (buffer-string) "const o = {\n  a: 1,\n  b: 2\n};"))
      (split-join-toggle)
      (should (equal (buffer-string) "const o = { a: 1, b: 2 };")))
    ;; Without tree-sitter: code block does NOT get an invalid trailing comma.
    (split-join-test--with-buffer js-mode "function f() { |return 1; }" "|"
      (split-join-split)
      (should-not (string-search ";," (buffer-string))))
    ;; With tree-sitter parent "object": adds trailing comma on split, deletes on join.
    (cl-letf (((symbol-function 'split-join--ts-active-p) (lambda () t))
              ((symbol-function 'split-join--ts-parent-type) (lambda (_) "object")))
      (split-join-test--with-buffer js-mode "const o = {|a: 1, b: 2};" "|"
        (split-join-toggle)
        (should (equal (buffer-string) "const o = {\n  a: 1,\n  b: 2,\n};"))
        (split-join-toggle)
        (should (equal (buffer-string) "const o = { a: 1, b: 2 };"))))
    ;; With tree-sitter parent "parenthesized_expression": no trailing comma.
    (cl-letf (((symbol-function 'split-join--ts-active-p) (lambda () t))
              ((symbol-function 'split-join--ts-parent-type)
               (lambda (_) "parenthesized_expression")))
      (split-join-test--with-buffer js-mode "const x = (|a + b);" "|"
        (split-join-split)
        (should (equal (buffer-string) "const x = (\n  a + b\n);"))))))

;;; JSON recipe

(ert-deftest split-join-lang-json ()
  (let ((js-indent-level 2)
        (indent-tabs-mode nil))
    (split-join-test--with-buffer js-json-mode "{|\"a\": 1, \"b\": 2}" "|"
      (split-join-toggle)
      ;; JSON never adds trailing commas.
      (should (equal (buffer-string) "{\n  \"a\": 1,\n  \"b\": 2\n}"))
      (split-join-toggle)
      (should (equal (buffer-string) "{ \"a\": 1, \"b\": 2 }")))))

;;; Python recipe

(ert-deftest split-join-lang-python ()
  (let ((python-indent-offset 4)
        (indent-tabs-mode nil))
    ;; Fallback without tree-sitter: list gets trailing comma on split, removed on join.
    (split-join-test--with-buffer python-mode "xs = [|1, 2, 3]" "|"
      (split-join-toggle)
      (should (equal (buffer-string) "xs = [\n    1,\n    2,\n    3,\n]"))
      (split-join-toggle)
      (should (equal (buffer-string) "xs = [1, 2, 3]")))
    ;; With tree-sitter "argument_list": trailing comma added & deleted.
    (cl-letf (((symbol-function 'split-join--ts-active-p) (lambda () t))
              ((symbol-function 'split-join--ts-parent-type)
               (lambda (_) "argument_list")))
      (split-join-test--with-buffer python-mode "fn(|a, b)" "|"
        (split-join-toggle)
        (should (equal (buffer-string) "fn(\n    a,\n    b,\n)"))
        (split-join-toggle)
        (should (equal (buffer-string) "fn(a, b)"))))
    ;; With tree-sitter "tuple": single-element `(a,)' preserves trailing comma!
    (cl-letf (((symbol-function 'split-join--ts-active-p) (lambda () t))
              ((symbol-function 'split-join--ts-parent-type)
               (lambda (_) "tuple")))
      (split-join-test--with-buffer python-mode "t = (\n    |a,\n)" "|"
        (split-join-join)
        (should (equal (buffer-string) "t = (a,)"))))))

;;; Lua recipe

(ert-deftest split-join-lang-lua ()
  (let ((split-join-mode-alist
         (cons '(split-join-test-lua-mode . split-join-recipe-lua)
               split-join-mode-alist)))
    ;; Lua tables get trailing comma on split and padding on join.
    (split-join-test--with-buffer split-join-test-lua-mode
        "local t = {|a = 1, b = 2}" "|"
      (split-join-toggle)
      (should (equal (buffer-string) "local t = {\n  a = 1,\n  b = 2,\n}"))
      (split-join-toggle)
      (should (equal (buffer-string) "local t = { a = 1, b = 2 }")))
    ;; Lua function calls do NOT get trailing commas or padding.
    (split-join-test--with-buffer split-join-test-lua-mode
        "fn(|a, b)" "|"
      (split-join-toggle)
      (should (equal (buffer-string) "fn(\n  a,\n  b\n)"))
      (split-join-toggle)
      (should (equal (buffer-string) "fn(a, b)")))))

;;; Nix recipe

(ert-deftest split-join-lang-nix ()
  (let ((split-join-mode-alist
         (cons '(split-join-test-nix-mode . split-join-recipe-nix)
               split-join-mode-alist)))
    ;; Attribute set splits on `;' and pads on join.
    (split-join-test--with-buffer split-join-test-nix-mode
        "{| a = 1; b = 2; }" "|"
      (split-join-toggle)
      (should (equal (buffer-string) "{\n  a = 1;\n  b = 2;\n}"))
      (split-join-toggle)
      (should (equal (buffer-string) "{ a = 1; b = 2; }")))
    ;; Function pattern splits on `,'.
    (split-join-test--with-buffer split-join-test-nix-mode
        "{ |pkgs, lib, ... }:" "|"
      (split-join-toggle)
      (should (equal (buffer-string) "{\n  pkgs,\n  lib,\n  ...\n}:"))
      (split-join-toggle)
      (should (equal (buffer-string) "{ pkgs, lib, ... }:")))
    ;; Nix list splits on whitespace and pads on join.
    (split-join-test--with-buffer split-join-test-nix-mode
        "[| a b c ]" "|"
      (split-join-toggle)
      (should (equal (buffer-string) "[\n  a\n  b\n  c\n]"))
      (split-join-toggle)
      (should (equal (buffer-string) "[ a b c ]")))
    ;; Parens are not split targets in Nix.
    (split-join-test--with-buffer split-join-test-nix-mode
        "(|a + b)" "|"
      (should-not (split-join-get-region)))))

;;; C recipe

(ert-deftest split-join-lang-c ()
  (let ((c-basic-offset 2)
        (indent-tabs-mode nil))
    (split-join-test--with-buffer c-mode
        "int main(void) {\n  foo(|a, b, c);\n}" "|"
      (split-join-toggle)
      (should (equal (buffer-string)
                     "int main(void) {\n  foo(\n      a,\n      b,\n      c\n  );\n}"))
      (split-join-toggle)
      (should (equal (buffer-string)
                     "int main(void) {\n  foo(a, b, c);\n}")))
    ;; Block comment /* ... */ is safe to join; line comment // is rejected.
    (split-join-test--with-buffer c-mode
        "foo(\n  |a, /* note */\n  b\n);" "|"
      (split-join-join)
      (should (equal (buffer-string) "foo(a, /* note */ b);")))
    (split-join-test--with-buffer c-mode
        "foo(\n  |a, // note\n  b\n);" "|"
      (should-error (split-join-join) :type 'user-error))))

;;; Recipe inheritance and overrides

(ert-deftest split-join-recipe-overrides ()
  (let ((js-indent-level 2)
        (indent-tabs-mode nil))
    ;; Partial override with `:inherit' disables JS bracket padding while
    ;; keeping indent-region from `split-join-recipe-js'.
    (let ((split-join-mode-alist
           (cons '(js-mode :inherit split-join-recipe-js :join-post nil)
                 split-join-mode-alist)))
      (split-join-test--with-buffer js-mode "const o = {\n  |a: 1,\n  b: 2\n};" "|"
        (split-join-join)
        (should (equal (buffer-string) "const o = {a: 1, b: 2};"))))
    ;; Buffer-local `setq-local' overrides the active mode recipe.
    (split-join-test--with-buffer js-mode "const o = {\n  |a: 1,\n  b: 2\n};" "|"
      (setq-local split-join-join-post-functions nil)
      (split-join-join)
      (should (equal (buffer-string) "const o = {a: 1, b: 2};")))
    ;; `nil' recipe disables preset for that mode.
    (let ((split-join-mode-alist
           (cons '(emacs-lisp-mode . nil) split-join-mode-alist))
          (split-join-indent-offset 2))
      (split-join-test--with-buffer emacs-lisp-mode "(foo |a, b)" "|"
        (split-join-split)
        (should (equal (buffer-string) "(\n  foo a,\n  b\n)"))))
    ;; Cyclic `:inherit' signals an error cleanly.
    (let ((cyclic (lambda () nil)))
      (cl-letf (((symbol-function 'split-join-test--cycle)
                 (lambda () (list :inherit 'split-join-test--cycle))))
        (should-error (split-join--resolve-recipe 'split-join-test--cycle))
        (ignore cyclic)))))

;;; Editing safety

(ert-deftest split-join-already-split ()
  (split-join-test--with-buffer fundamental-mode "f(|a,\n  b, c)" "|"
    (let ((split-join-indent-offset 2))
      (split-join-split)
      (should (equal (buffer-string) "f(\n  a,\n  b,\n  c\n)"))))
  (split-join-test--with-buffer python-mode "f(|a,\n    b)" "|"
    (split-join-split)
    (should (equal (buffer-string) "f(\n    a,\n    b\n)"))
    (let ((before (buffer-string)))
      (split-join-split)
      (should (equal (buffer-string) before))))
  (split-join-test--with-buffer emacs-lisp-mode "(list |x y z)" "|"
    (split-join-split)
    (let ((before (buffer-string)))
      (split-join-split)
      (should (equal (buffer-string) before)))))

(ert-deftest split-join-preserve-python-commas ()
  ;; Parentheses and subscripts can denote tuples, even without a parser.
  (dolist (pair '(("t = (\n    a,\n)" . "t = (a,)")
                  ("arr[\n    i,\n]" . "arr[i,]")))
    (split-join-test--with-buffer python-mode (car pair) nil
      (re-search-forward "[[(]")
      (split-join-join)
      (should (equal (buffer-string) (cdr pair))))))

(ert-deftest split-join-python-ambiguous-brackets ()
  (dolist (text '("arr[i]" "arr[1:]" "ys = [x for x in xs]"
                  "ys = [a for a, b in pairs]" "s = {x for x in xs}"))
    (split-join-test--with-buffer python-mode text nil
      (re-search-forward "[[{]")
      (split-join-split)
      (should (string-search "\n" (buffer-string)))
      (should-not (string-match-p ",[ \t\n]*[]}]"
                                  (buffer-string)))
      (split-join-join)
      (should (equal (buffer-string) text)))))

(ert-deftest split-join-protect-multiline-literals ()
  (dolist (case '((python-mode "f(\n    \"\"\"a\n  b\"\"\",\n    c\n)")
                  (js-mode "f(\n  `a\n  b`,\n  c\n)")
                  (emacs-lisp-mode "(list \"ab\n  cd\" x)")))
    (with-temp-buffer
      (insert (cadr case))
      (funcall (car case))
      (goto-char (point-min))
      (search-forward "(")
      (should-error (split-join-toggle) :type 'user-error)
      (should (equal (buffer-string) (cadr case))))))

(ert-deftest split-join-preserve-block-comments ()
  (split-join-test--with-buffer c-mode "f(|a, /* note */ b);" "|"
    (split-join-split)
    (should (string-search "/* note */ b" (buffer-string)))
    (split-join-join)
    (should (equal (buffer-string) "f(a, /* note */ b);")))
  (split-join-test--with-buffer c-mode "f(\n  |a,\n  /* note */ b\n);" "|"
    (split-join-join)
    (should (equal (buffer-string) "f(a, /* note */ b);"))))

(ert-deftest split-join-inline-comments ()
  (split-join-test--with-buffer python-mode "x = 1  # f(|a, b)" "|"
    (split-join-split)
    (let ((before (buffer-string)))
      (split-join-split)
      (should (equal (buffer-string) before)))
    (should (equal (length (split-string (buffer-string) "\n")) 4))
    (goto-char (point-min))
    (while (search-forward "\n" nil t)
      (should (looking-at "[ \t]*#")))
    (goto-char (point-min))
    (search-forward "f(")
    (split-join-join)
    (should (equal (buffer-string) "x = 1  # f(a, b)")))
  ;; Do not treat unrelated comments as a single bracket pair.
  (split-join-test--with-buffer python-mode "# f(|a,\nx = 1\n# b)" "|"
    (should-error (split-join-join) :type 'user-error)))

(ert-deftest split-join-js-array-holes ()
  (dolist (pair '(("[\n  1,\n  ,\n]" . "[1, ,]")
                  ("[\n  ,\n]" . "[,]")
                  ("[\n  1,\n  2,\n]" . "[1, 2]")))
    (split-join-test--with-buffer js-mode (car pair) nil
      (split-join-join)
      (should (equal (buffer-string) (cdr pair))))))

(ert-deftest split-join-js-parser ()
  (skip-unless (and (fboundp 'treesit-available-p) (treesit-available-p)
                    (treesit-language-available-p 'javascript)))
  (dolist (text '("function f(|x, ...args) {}" "const f = (|...args) => 1;"
                  "const {|x, ...rest} = obj;" "const [|a, ...tail] = xs;"))
    (split-join-test--with-buffer js-mode text "|"
      (treesit-parser-create 'javascript)
      (split-join-split)
      (should (string-search "\n" (buffer-string)))
      (should-not (string-match-p ",[ \t\n]*[]})]" (buffer-string)))))
  (split-join-test--with-buffer js-mode "f(|a, b)" "|"
    (treesit-parser-create 'javascript)
    (split-join-split)
    (should (string-search "b,\n" (buffer-string))))
  (split-join-test--with-buffer js-mode "function f(|x = \"...\", y) {}" "|"
    (treesit-parser-create 'javascript)
    (split-join-split)
    (should (string-search "y,\n" (buffer-string))))
  (split-join-test--with-buffer js-mode "const xs = [|1, /* end */];" "|"
    (treesit-parser-create 'javascript)
    (split-join-split)
    (split-join-join)
    (should (equal (buffer-string) "const xs = [1, /* end */];"))))

(ert-deftest split-join-typescript-parser ()
  (skip-unless (and (fboundp 'treesit-available-p) (treesit-available-p)
                    (treesit-language-available-p 'typescript)))
  (split-join-test--with-buffer typescript-ts-mode
      "function f(|a: number, ...args: string[]) {}" "|"
    (split-join-split)
    (should (string-search "...args: string[]\n" (buffer-string)))))

(ert-deftest split-join-python-parser ()
  (skip-unless (and (fboundp 'treesit-available-p) (treesit-available-p)
                    (treesit-language-available-p 'python)))
  (split-join-test--with-buffer python-mode "arr[\n    |i,\n]" "|"
    (treesit-parser-create 'python)
    (split-join-join)
    (should (equal (buffer-string) "arr[i,]")))
  (split-join-test--with-buffer python-mode "x = [|a, b]" "|"
    (treesit-parser-create 'python)
    (split-join-toggle)
    (should (string-search "b,\n" (buffer-string)))
    (split-join-toggle)
    (should (equal (buffer-string) "x = [a, b]"))))

;;; Extra edge cases

(ert-deftest split-join-edge-cases ()
  ;; Already has trailing comma -> split must NOT duplicate it.
  (let ((python-indent-offset 4))
    (split-join-test--with-buffer python-mode "xs = [|1, 2,]" "|"
      (split-join-split)
      (should (equal (buffer-string) "xs = [\n    1,\n    2,\n]"))))
  ;; Point inside inner call splits only the inner call, not the outer call.
  (let ((split-join-use-mode-alist nil)
        (split-join-indent-offset 2))
    (split-join-test--with-buffer prog-mode "outer(a, inner(|1, 2), b)" "|"
      (split-join-split)
      (should (equal (buffer-string) "outer(a, inner(\n  1,\n  2\n), b)")))
    ;; Point directly on opening `(' and directly on closing `)' both detect it.
    (split-join-test--with-buffer prog-mode "foo|(a, b)" "|"
      (split-join-split)
      (should (equal (buffer-string) "foo(\n  a,\n  b\n)")))
    (split-join-test--with-buffer prog-mode "foo(a, b|)" "|"
      (split-join-split)
      (should (equal (buffer-string) "foo(\n  a,\n  b\n)")))
    ;; Point right after closing `)' works outside Evil normal state.
    (split-join-test--with-buffer prog-mode "foo(a, b)|" "|"
      (split-join-split)
      (should (equal (buffer-string) "foo(\n  a,\n  b\n)")))
    ;; Extra trailing whitespace on multiline items collapses cleanly on join.
    (split-join-test--with-buffer prog-mode "foo(\n  |a,   \n  b   \n)" "|"
      (split-join-join)
      (should (equal (buffer-string) "foo(a, b)"))))
  ;; Lisp `let' bindings list (starts with a sublist -> layout 0).
  (split-join-test--with-buffer emacs-lisp-mode "(let ((|a 1) (b 2) (c 3))\n  (+ a b c))" "|"
    ;; Point is inside (a 1), move to outer binding list opening `('.
    (goto-char (point-min))
    (search-forward "(let ")
    (split-join-split)
    (should (equal (buffer-string)
                   "(let ((a 1)\n      (b 2)\n      (c 3))\n  (+ a b c))"))))

(provide 'split-join-test)
;;; split-join-test.el ends here
