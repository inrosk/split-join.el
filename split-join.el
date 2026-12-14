;;; split-join.el --- Split and join bracketed arguments and lists -*- lexical-binding: t; -*-

;; Author: inrosk <35920940+inrosk@users.noreply.github.com>
;; Maintainer: inrosk <35920940+inrosk@users.noreply.github.com>
;; URL: https://github.com/inrosk/split-join.el
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, languages, convenience
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Split or join bracketed arguments, lists, objects, and expressions
;; between single-line and multiline layouts:
;;
;;   `split-join-toggle' - split if brackets are on one line, join otherwise
;;   `split-join-split'  - put each argument on its own line
;;   `split-join-join'   - put all arguments onto a single line
;;
;; Detection uses Emacs's `syntax-ppss': brackets and separators inside
;; strings and comments are ignored when point is in code.  Splitting
;; line comments preserves their leaders.  Joins that would change a
;; multiline string or cross a comment boundary signal a user error.
;;
;; Built-in language recipes (`split-join-mode-alist') configure Lisp,
;; JavaScript/TypeScript, JSON, Python, Lua, Nix, and C-like modes lazily
;; with zero mode hooks required.  Recipes can be overridden per mode
;; (including partial overrides via `:inherit') or per buffer via
;; `setq-local' / `.dir-locals.el'.
;;
;; Optional `treesit' integration makes trailing-separator hooks aware of
;; syntactic context (for example, adding trailing commas in JS calls and
;; objects while skipping `(a + b)', and preserving single-element Python
;; tuples `(a,)' when joining).

;;; Code:

(require 'cl-lib)
(require 'regexp-opt)
(require 'subr-x)

(defvar evil-shift-width)
(defvar evil-visual-selection)
(defvar evil-visual-region-expanded)
(declare-function evil-normal-state-p "evil-states")
(declare-function evil-visual-state-p "evil-states")
(declare-function evil-exit-visual-state "evil-states")
(declare-function evil-set-command-property "evil-common")
(declare-function treesit-available-p "treesit")
(declare-function treesit-parser-list "treesit")
(declare-function treesit-node-at "treesit")
(declare-function treesit-node-parent "treesit")
(declare-function treesit-node-type "treesit")
(declare-function treesit-search-subtree "treesit")

;;;; Customization

(defgroup split-join nil
  "Split and join bracketed arguments and lists."
  :group 'editing
  :prefix "split-join-")

(defcustom split-join-brackets
  '((?\( . ?\)) (?\[ . ?\]) (?\{ . ?\}))
  "Alist of (OPEN . CLOSE) characters that can contain arguments.
Detection is syntax-aware, so a pair such as `(?< . ?>)' works even in
modes where angle brackets do not have paren syntax."
  :type '(alist :key-type character :value-type character))

(defcustom split-join-separator ","
  "Regexp matching an argument separator.
Use the empty string to only split after the opening and before the
closing bracket.  May also be an alist of (OPEN-CHAR . REGEXP) for
brackets needing different separators (for example `;' in Nix attribute
sets and whitespace in lists); key t provides the fallback."
  :type '(choice regexp
                 (alist :key-type (choice character (const t))
                        :value-type regexp)))

(defcustom split-join-exclude-pairs
  '((?\( . ?\)) (?\[ . ?\]) (?\{ . ?\}))
  "Bracket pairs inside which separators are ignored.
Combined with `split-join-brackets'.  Strings and comments are always
excluded via `syntax-ppss'."
  :type '(alist :key-type character :value-type character))

(defcustom split-join-split-pre-functions nil
  "Pipeline functions called before splitting.
Each takes a list of integer positions and returns a list of positions."
  :type '(repeat function))

(defcustom split-join-split-post-functions nil
  "Pipeline functions called after splitting.
Each takes a list of markers (ending with the closing bracket) and
returns a list of positions."
  :type '(repeat function))

(defcustom split-join-join-pre-functions nil
  "Pipeline functions called before joining.
Each takes a list of integer positions and returns a list of positions."
  :type '(repeat function))

(defcustom split-join-join-post-functions nil
  "Pipeline functions called after joining.
Each takes a list of markers (ending with the closing bracket) and
returns a list of positions."
  :type '(repeat function))

(defcustom split-join-indent-offset nil
  "Indent step used when splitting without `split-join-indent-function'.
When nil, uses `evil-shift-width' if bound, otherwise `standard-indent'."
  :type '(choice (const :tag "Auto" nil) integer))

(defcustom split-join-indent-function nil
  "Function called with (BEG END) to indent newly split lines, or nil.
When nil, split lines copy the original line's indent plus one
`split-join-indent-offset'.  When non-nil (for example `indent-region'),
the mode's own indentation rules apply.  Commented lines always use the
simple indent rule."
  :type '(choice (const :tag "Copy indent + offset" nil)
                 (function :tag "Indent function (BEG END)")))

(defcustom split-join-max-scan 20000
  "Maximum number of characters to scan for an enclosing bracket, or nil."
  :type '(choice (const :tag "Unlimited" nil) integer))

(defcustom split-join-lisp-keep-alist
  '(("defun" . 2) ("defmacro" . 2) ("defsubst" . 2)
    ("cl-defun" . 2) ("cl-defmacro" . 2) ("cl-defsubst" . 2)
    ("cl-defgeneric" . 2) ("defalias" . 2)
    ("defvar" . 2) ("defvar-local" . 2) ("defconst" . 2)
    ("defcustom" . 2) ("defgroup" . 2) ("defface" . 2))
  "How many elements after the head stay on the first line in Lisp forms.
Alist of (HEAD-SYMBOL-NAME . N).  Unlisted forms keep 1 element:
`(foo a' followed by remaining elements aligned under `a'."
  :type '(alist :key-type string :value-type integer))

(defcustom split-join-use-mode-alist t
  "When non-nil, apply matching recipes from `split-join-mode-alist' lazily.
Any buffer-local `split-join-*' variable still overrides the recipe."
  :type 'boolean)

(defcustom split-join-mode-alist
  '(((emacs-lisp-mode lisp-data-mode lisp-mode
      clojure-mode clojure-ts-mode scheme-mode)
     . split-join-recipe-lisp)
    ((js-base-mode js-mode js2-mode rjsx-mode
      typescript-ts-base-mode typescript-mode tsx-ts-mode)
     . split-join-recipe-js)
    ((json-ts-mode json-mode js-json-mode)
     . split-join-recipe-json)
    ((python-base-mode python-mode)
     . split-join-recipe-python)
    ((lua-mode lua-ts-mode)
     . split-join-recipe-lua)
    ((nix-mode nix-ts-mode)
     . split-join-recipe-nix)
    ((c-mode-common c-ts-base-mode
      rust-mode rust-ts-mode go-mode go-ts-mode
      css-mode css-ts-mode)
     . split-join-recipe-cc))
  "Alist mapping major modes to split-join recipes.
Each entry has the form (MODE-OR-MODES . RECIPE) matched with
`derived-mode-p' in order (first match wins).

RECIPE may be:
- A function symbol returning a recipe plist (such as
  `split-join-recipe-js').
- A plist of keys: `:brackets', `:separator', `:exclude-pairs',
  `:indent-offset', `:indent-function', `:split-pre', `:split-post',
  `:join-pre', `:join-post', and optional `:inherit' naming a base
  recipe to override selectively.
- nil to disable recipes for those modes and use plain defaults."
  :type '(alist :key-type (choice symbol (repeat symbol))
                :value-type (choice (const :tag "Plain defaults" nil)
                                    function
                                    plist)))

;;;; Syntax-aware scanning

(defun split-join--state-ctx (state)
  "Return the context key for `syntax-ppss' STATE.
Returns nil for code, `comment' for comments, or string start position."
  (cond ((nth 4 state) 'comment)
        ((nth 3 state) (nth 8 state))
        (t nil)))

(defun split-join--ppss (pos)
  "Return `syntax-ppss' at POS without moving point."
  (save-excursion (syntax-ppss pos)))

(defun split-join--ctx-at (pos)
  "Return the syntax context key at POS."
  (split-join--state-ctx (split-join--ppss pos)))

(defun split-join--in-ctx-p (pos ctx)
  "Return non-nil if the character at POS is in context CTX and unescaped."
  (let ((state (split-join--ppss pos)))
    (and (not (nth 5 state))
         (equal ctx (split-join--state-ctx state)))))

(defun split-join--chars (pairs)
  "Return a flat list of all opening and closing characters in PAIRS."
  (cl-loop for p in pairs collect (car p) collect (cdr p)))

(defun split-join--scan-limit (pos dir)
  "Return the scan boundary from POS in direction DIR (1 or -1)."
  (if dir
      (if (> dir 0)
          (if split-join-max-scan
              (min (point-max) (+ pos split-join-max-scan))
            (point-max))
        (if split-join-max-scan
            (max (point-min) (- pos split-join-max-scan))
          (point-min)))
    pos))

(defun split-join--match-forward (open-pos pair)
  "Return position of the closing bracket matching OPEN-POS for PAIR, or nil."
  (let* ((o (car pair))
         (ctx (split-join--ctx-at open-pos))
         (re (regexp-opt-charset (list o (cdr pair))))
         (limit (split-join--scan-limit open-pos 1))
         (depth 0)
         res)
    (save-excursion
      (save-match-data
        (goto-char (1+ open-pos))
        (while (and (not res) (re-search-forward re limit t))
          (let ((b (match-beginning 0)))
            (when (split-join--in-ctx-p b ctx)
              (cond ((eq (char-after b) o) (cl-incf depth))
                    ((= depth 0) (setq res b))
                    (t (cl-decf depth))))))))
    res))

(defun split-join--find-enclosing-1 (pos pairs)
  "Find smallest (OPEN . CLOSE) around POS within its syntax context.
Only bracket PAIRS are considered."
  (let* ((ctx (split-join--ctx-at pos))
         (re (regexp-opt-charset (split-join--chars pairs)))
         (limit (split-join--scan-limit pos -1))
         (depths (make-vector (length pairs) 0))
         res)
    (save-excursion
      (save-match-data
        (goto-char (min (point-max) (1+ pos)))
        (while (and (not res) (re-search-backward re limit t))
          (let ((b (point)))
            (when (split-join--in-ctx-p b ctx)
              (let ((c (char-after b))
                    (i 0))
                (dolist (pair pairs)
                  (cond
                   ((and (not res) (eq c (cdr pair)))
                    ;; Closing bracket directly under point is not passed over.
                    (unless (= b pos) (cl-incf (aref depths i))))
                   ((and (not res) (eq c (car pair)))
                    (if (> (aref depths i) 0)
                        (cl-decf (aref depths i))
                      (let ((m (split-join--match-forward b pair)))
                        (when (and m (>= m pos))
                          (setq res (cons b m)))))))
                  (cl-incf i))))))))
    res))

(defun split-join--find-enclosing (pos pairs)
  "Return (OPEN . CLOSE) of the smallest bracket pair from PAIRS around POS.
A bracket under POS counts as inside its own pair.  When POS is inside a
string or comment, brackets inside it are tried first, then surrounding
code."
  (or (split-join--find-enclosing-1 pos pairs)
      (when-let* ((start (nth 8 (split-join--ppss pos))))
        (split-join--find-enclosing start pairs))))

(defun split-join--find-region ()
  "Return (OPEN . CLOSE) for the brackets around point, or nil."
  (or (split-join--find-enclosing (point) split-join-brackets)
      ;; Outside Evil normal state, point sits between characters: also accept
      ;; a bracket immediately before point.
      (and (> (point) (point-min))
           (not (and (featurep 'evil) (fboundp 'evil-normal-state-p)
                     (evil-normal-state-p)))
           (memq (char-before) (split-join--chars split-join-brackets))
           (split-join--find-enclosing (1- (point)) split-join-brackets))))

(defun split-join--separator-for (open-char)
  "Return the separator regexp for brackets opened by OPEN-CHAR."
  (if (stringp split-join-separator)
      split-join-separator
    (or (cdr (assq open-char split-join-separator))
        (cdr (assq t split-join-separator))
        "")))

(defun split-join--balanced-opener-p (pos pair close)
  "Return non-nil if opener PAIR at POS should enter nesting before CLOSE.
Standard paren-syntax openers always nest; non-paren openers (like `<')
only nest when a matching closer exists before CLOSE."
  (or (eq (char-syntax (car pair)) ?\()
      (when-let* ((m (split-join--match-forward pos pair)))
        (< m close))))

(defun split-join--find-separators (open close)
  "Return positions of the last character of each top-level separator.
Scans strictly between OPEN and CLOSE.  A trailing separator immediately
before CLOSE is omitted."
  (let* ((pairs (cl-remove-duplicates
                 (append split-join-brackets split-join-exclude-pairs)
                 :test #'equal))
         (ctx (split-join--ctx-at open))
         (re (concat "\\(?:" (split-join--separator-for (char-after open)) "\\)\\|"
                     (regexp-opt-charset (split-join--chars pairs))))
         stack seps)
    (save-excursion
      (save-match-data
        (goto-char (1+ open))
        (while (and (< (point) close) (re-search-forward re close t))
          (let ((b (match-beginning 0))
                (e (match-end 0)))
            (when (= b e) (forward-char 1))
            (when (and (< b e) (split-join--in-ctx-p b ctx))
              (let* ((c (char-after b))
                     (open-pair (and (= (- e b) 1) (assq c pairs)))
                     (close-pair (and (= (- e b) 1) (rassq c pairs))))
                (cond
                 ((and close-pair stack (eq c (car stack)))
                  (pop stack))
                 ((and open-pair (split-join--balanced-opener-p b open-pair close))
                  (push (cdr open-pair) stack))
                 ((and close-pair (memq c stack))
                  (while (and stack (not (eq c (car stack))))
                    (pop stack))
                  (pop stack))
                 ((and (null stack) (not open-pair) (not close-pair))
                  (push (list b e) seps)))))))
        (setq seps (nreverse seps))
        ;; Drop whitespace-only separators before the first element (`[ a b ]').
        (setq seps (cl-remove-if
                    (lambda (sep)
                      (and (string-blank-p
                            (buffer-substring-no-properties (car sep) (cadr sep)))
                           (string-blank-p
                            (buffer-substring-no-properties (1+ open) (car sep)))))
                    seps))
        ;; Drop trailing separator immediately before CLOSE.
        (when seps
          (goto-char (cadr (car (last seps))))
          (skip-chars-forward " \t\r\n")
          (when (= (point) close)
            (setq seps (butlast seps))))))
    (mapcar (lambda (sep) (1- (cadr sep))) seps)))

(defun split-join--split-positions (region)
  "Return the character positions after which REGION should be split."
  (let ((open (car region))
        (close (cdr region)))
    (save-excursion
      (goto-char close)
      (skip-chars-backward " \t\r\n" (1+ open))
      (when (> (point) (1+ open))
        (append (list open)
                (unless (string-empty-p (split-join--separator-for (char-after open)))
                  (split-join--find-separators open close))
                (list (1- (point))))))))

(defun split-join--line-last-char-pos ()
  "Return position of the last non-blank character on the current line.
For blank lines return the line beginning position."
  (let ((bol (line-beginning-position)))
    (save-excursion
      (end-of-line)
      (skip-chars-backward " \t" bol)
      (if (= (point) bol) bol (1- (point))))))

(defun split-join--join-positions (region)
  "Return the last character position of every line in REGION except the last."
  (let ((close (cdr region))
        (comment-p (eq (split-join--ctx-at (car region)) 'comment))
        res)
    (save-excursion
      (goto-char (car region))
      (while (< (line-end-position) close)
        (let ((state (split-join--ppss (line-end-position))))
          (when (nth 3 state)
            (user-error "Cannot join across a newline in a string"))
          (unless (eq comment-p (and (nth 4 state) t))
            (user-error "Cannot join across a comment boundary")))
        (push (split-join--line-last-char-pos) res)
        (forward-line 1)))
    (nreverse res)))

(defun split-join--same-line-p (a b)
  "Return non-nil if positions A and B are on the same line."
  (save-excursion
    (goto-char a)
    (<= b (line-end-position))))

(defun split-join--pos (x)
  "Return X as an integer buffer position (accepting an integer or marker)."
  (if (markerp x) (marker-position x) x))

(defun split-join--positions-inside-brackets-p (first last brackets)
  "Return non-nil if FIRST and LAST delimit a matching pair from BRACKETS."
  (let* ((first (split-join--pos first))
         (last (split-join--pos last))
         (pair (assq (char-after first) brackets)))
    (and pair
         (eq (char-after last) (cdr pair))
         (eql (split-join--match-forward first pair) last))))

(defun split-join--normalize (positions)
  "Return POSITIONS as a sorted list of unique integers."
  (sort (delete-dups (mapcar #'split-join--pos positions)) #'<))

;;;; Indentation and comments

(defun split-join--comment-leaders ()
  "Return a list of trimmed comment leader strings for the current buffer."
  (let (res)
    (dolist (s (list comment-start comment-continue))
      (when (stringp s)
        (let ((l (string-trim s)))
          (unless (string-empty-p l) (push l res)))))
    (nreverse res)))

(defun split-join--leader-regexp (leader)
  "Return a regexp matching indent, LEADER (possibly repeated), and spaces."
  (concat "\\`[ \t]*" (regexp-quote leader)
          "\\(?:" (regexp-quote (substring leader -1)) "\\)*"
          "[ \t]*"))

(defun split-join-get-indent-part (line &optional ignore-comments)
  "Return the leading indent prefix of LINE.
Includes a comment leader and trailing spaces when LINE is commented,
unless IGNORE-COMMENTS is non-nil."
  (let ((best ""))
    (unless ignore-comments
      (dolist (l (split-join--comment-leaders))
        (when (string-match (split-join--leader-regexp l) line)
          (let ((m (match-string 0 line)))
            (when (> (length m) (length best)) (setq best m))))))
    (if (> (length best) 0)
        best
      (string-match "\\`[ \t]*" line)
      (match-string 0 line))))

(defun split-join--indent-pad ()
  "Return one indentation step string for the current buffer."
  (if indent-tabs-mode
      "\t"
    (make-string
     (or split-join-indent-offset
         (and (bound-and-true-p evil-shift-width) evil-shift-width)
         (and (derived-mode-p 'js-base-mode 'js-mode)
              (bound-and-true-p js-indent-level))
         (and (derived-mode-p 'python-base-mode 'python-mode)
              (bound-and-true-p python-indent-offset))
         (and (derived-mode-p 'c-mode-common)
              (bound-and-true-p c-basic-offset))
         standard-indent)
     ?\s)))

(defun split-join--native-indent-p (first)
  "Use the mode's indentation for a split starting at FIRST in code."
  (and split-join-indent-function
       (not (split-join--ctx-at first))
       (not (memq indent-line-function
                  '(indent-relative indent-relative-first-indent-point
                    indent-to-left-margin)))))

;;;; Low-level split and join

(defun split-join--line-comment-prefix (state)
  "Return the line comment leader at syntax STATE, including its spacing.
Reject block comments and unrecognized leaders rather than exposing code."
  (when (nth 4 state)
    (let ((prefix (split-join-get-indent-part
                   (buffer-substring-no-properties
                    (nth 8 state) (line-end-position)))))
      (when (or (not (string-empty-p (or comment-end "")))
                (string-blank-p prefix))
        (user-error "Cannot safely continue this comment"))
      prefix)))

(defun split-join--split-at-marker (m indent pad)
  "Break after M unless already split.  Return non-nil on change.
Use INDENT from the opening line and add PAD after any comment leader."
  (save-excursion
    (goto-char (min (1+ (marker-position m)) (point-max)))
    (skip-chars-backward " \t")
    (unless (or (bolp) (looking-at-p "[ \t]*$"))
      (let* ((state (split-join--ppss (point)))
             (leader (split-join--line-comment-prefix state)))
        (when (nth 3 state)
          (user-error "Cannot split inside a string"))
        ;; A closing bracket on its own commented line already has a break.
        (unless (and leader (<= (point) (+ (nth 8 state) (length leader))))
          (delete-horizontal-space)
          ;; Whitespace separators collapse to point.  Keep their markers
          ;; on the original line so indentation starts on the next one.
          (let ((break (point)))
            (insert "\n" indent (or leader "") pad)
            (when (> m break) (set-marker m break)))
          t)))))

(defun split-join--join-at-marker (m)
  "Join the line containing marker M with the following line.
Omits the separator space directly after an opening bracket or directly
before a closing bracket."
  (save-excursion
    (goto-char m)
    (let ((eol (line-end-position)))
      (when (< eol (point-max))
        (let* ((above (progn (goto-char eol)
                             (skip-chars-backward " \t" (line-beginning-position))
                             (point)))
               (next-bol (1+ eol))
               (next-line (buffer-substring-no-properties
                           next-bol
                           (save-excursion (goto-char next-bol)
                                           (line-end-position))))
               (leader (split-join--line-comment-prefix (split-join--ppss eol)))
               (prefix (split-join-get-indent-part next-line (not leader)))
               (below (+ next-bol (length prefix)))
               (pairs (append split-join-brackets split-join-exclude-pairs))
               (prev (and (> above (point-min)) (char-before above)))
               (next (char-after below))
               (pad (if (or (and prev (assq prev pairs))
                            (and next (rassq next pairs)))
                        ""
                      " ")))
          (when (and leader
                     (not (equal (string-trim leader) (string-trim prefix))))
            (user-error "Cannot join lines with different comment leaders"))
          (delete-region above below)
          (goto-char above)
          (insert pad))))))

(defun split-join--split-at-markers (positions)
  "Split at POSITIONS and return markers tracking those characters."
  (when positions
    (let* ((marks (mapcar (lambda (p) (copy-marker p t))
                          (split-join--normalize positions)))
           (first (car marks))
           (last (car (last marks)))
           (native (split-join--native-indent-p first))
           (indent (save-excursion
                     (goto-char first)
                     (back-to-indentation)
                     (buffer-substring-no-properties (line-beginning-position)
                                                     (point))))
           (pad (if native "" (split-join--indent-pad)))
           (cursor (copy-marker (point) t))
           changed)
      (unwind-protect
          (progn
            (dolist (m (reverse marks))
              (when (split-join--split-at-marker m indent (if (eq m last) "" pad))
                (setq changed t)))
            (when (and changed native)
              (goto-char first)
              (forward-line 1)
              (let ((beg (point))
                    (inhibit-message t))
                (goto-char last)
                (funcall split-join-indent-function beg (line-end-position 2))))
            (when changed marks))
        (goto-char cursor)
        (set-marker cursor nil)))))

(defun split-join--join-at-markers (positions)
  "Join at POSITIONS and return markers tracking those characters."
  (let ((positions (split-join--normalize positions)))
    (when positions
      (let ((cursor (copy-marker (point) t))
            (marks (mapcar (lambda (p) (copy-marker p t)) positions)))
        (unwind-protect
            (progn
              (dolist (m (reverse marks))
                (split-join--join-at-marker m))
              (goto-char cursor))
          (set-marker cursor nil))
        marks))))

(defun split-join--free (positions)
  "Convert POSITIONS to integers and release any markers."
  (mapcar (lambda (p)
            (if (markerp p)
                (prog1 (marker-position p) (set-marker p nil))
              p))
          positions))

(defun split-join-split-at (positions)
  "Split lines after the characters at POSITIONS.
Return the updated integer positions."
  (split-join--free (split-join--split-at-markers positions)))

(defun split-join-join-at (positions)
  "Join the lines of POSITIONS with the lines following them.
Return the updated integer positions."
  (split-join--free (split-join--join-at-markers positions)))

;;;; Hook generators

(defun split-join--ts-active-p ()
  "Return non-nil if the current buffer has an active tree-sitter parser."
  (and (fboundp 'treesit-available-p)
       (treesit-available-p)
       (treesit-parser-list)))

(defun split-join--ts-parent-type (pos)
  "Return the tree-sitter parent node type at POS, or nil."
  (when (split-join--ts-active-p)
    (when-let* ((node (treesit-node-at (split-join--pos pos)))
                (parent (treesit-node-parent node)))
      (treesit-node-type parent))))

(defun split-join-gen-pad-brackets (&rest opts)
  "Return a join post-hook that pads brackets, like `{ a, b }'.
OPTS is a plist accepting `:pad' (default \" \") and `:brackets'
\(defaulting to active `split-join-brackets')."
  (let ((pad (or (plist-get opts :pad) " "))
        (opt-brackets (plist-get opts :brackets)))
    (lambda (positions)
      (let ((brackets (or opt-brackets split-join-brackets)))
        (when (and positions (not (string-empty-p pad)))
          (let ((first (split-join--pos (car positions)))
                (last (split-join--pos (car (last positions)))))
            (when (and (split-join--positions-inside-brackets-p
                        first last brackets)
                       (> (- last first) 1))
              (save-excursion
                (goto-char last)
                (insert pad)
                (goto-char (1+ first))
                (insert pad))))))
      positions)))

(defun split-join-gen-add-trailing-separator (&rest opts)
  "Return a split post-hook that inserts a trailing separator.
OPTS is a plist accepting:
  `:sep'               separator string (default \",\")
  `:when'              optional predicate called with OPEN and CLOSE positions
  `:brackets'          bracket pairs to act on (default `split-join-brackets')
  `:parent-types'      tree-sitter parent node type names; when tree-sitter
                       is active, only add the separator for matching parents
  `:fallback-brackets' bracket pairs to act on when `:parent-types' is given
                       but tree-sitter is inactive (default: none)."
  (let ((sep (or (plist-get opts :sep) ","))
        (opt-brackets (plist-get opts :brackets))
        (predicate (plist-get opts :when))
        (types (plist-get opts :parent-types))
        (fallback (plist-get opts :fallback-brackets)))
    (lambda (positions)
      (when (>= (length positions) 3)
        (let* ((brackets (or opt-brackets split-join-brackets))
               (first (split-join--pos (car positions)))
               (last (split-join--pos (car (last positions))))
               (ts (and types (split-join--ts-active-p)))
               (allowed (cond ((not types) brackets)
                              (ts brackets)
                              (t fallback))))
          (when (and allowed
                     (split-join--positions-inside-brackets-p first last allowed)
                     (not (split-join--ctx-at first))
                     (or (not predicate) (funcall predicate first last))
                     (or (not ts)
                         (member (split-join--ts-parent-type first) types)))
            (save-excursion
              (goto-char last)
              ;; A trailing comment is not another element.
              (forward-comment (- (point-max)))
              (unless (or (<= (point) (1+ first))
                          (looking-back (regexp-quote sep) first))
                (insert sep))))))
      positions)))

(defun split-join-gen-del-trailing-separator (&rest opts)
  "Return a join post-hook that removes a trailing separator.
OPTS is a plist accepting:
  `:sep'               separator string (default \",\")
  `:when'              optional predicate called with OPEN and CLOSE positions
  `:brackets'          bracket pairs to act on (default `split-join-brackets')
  `:skip-parent-types' tree-sitter parent node type names to leave untouched
                       (for example \"tuple\" in Python so `(a,)' stays valid)."
  (let ((sep (or (plist-get opts :sep) ","))
        (opt-brackets (plist-get opts :brackets))
        (predicate (plist-get opts :when))
        (skip-types (plist-get opts :skip-parent-types)))
    (lambda (positions)
      (when positions
        (let ((brackets (or opt-brackets split-join-brackets))
              (first (split-join--pos (car positions)))
              (last (split-join--pos (car (last positions)))))
          (when (and (split-join--positions-inside-brackets-p first last brackets)
                     (not (split-join--ctx-at first))
                     (or (not predicate) (funcall predicate first last))
                     (not (and skip-types
                               (member (split-join--ts-parent-type first)
                                       skip-types))))
            (save-excursion
              (goto-char last)
              (when (looking-back (concat (regexp-quote sep) "[ \t]*")
                                  (line-beginning-position))
                (delete-region (match-beginning 0)
                               (+ (match-beginning 0) (length sep))))))))
      positions)))

;;;; Lisp layout

(defconst split-join-lisp--pair-heads
  '("setq" "setq-local" "setq-default" "setf" "psetq" "cl-psetf" "cl-psetq")
  "Lisp form heads whose arguments are alternating VARIABLE VALUE pairs.")

(defun split-join-lisp--layout (open)
  "Return the break layout for the Lisp form starting at OPEN.
Returns an integer N (elements kept on the first line before breaking),
or a cons (pairs . F) to break after every second element starting at F."
  (save-excursion
    (goto-char open)
    (let ((quoted (memq (char-before) '(?' ?` ?#)))
          (vector (eq (char-after) ?\[)))
      (goto-char (1+ open))
      (skip-chars-forward " \t")
      (cond
       ((looking-at ":") '(pairs . 1))
       ((or quoted vector) 0)
       ((looking-at "\\(?:\\sw\\|\\s_\\)+")
        (let ((name (match-string-no-properties 0)))
          (cond ((member name split-join-lisp--pair-heads) '(pairs . 2))
                ((cdr (assoc name split-join-lisp-keep-alist)))
                (t 1))))
       (t 0)))))

(defun split-join-lisp-break-positions (positions)
  "Split pre-hook choosing idiomatic Lisp line breaks for POSITIONS.
Keeps the head and initial argument(s) on the first line, keeps
`:keyword' attached to its value, and leaves the closing delimiter on
the last element's line."
  (when (cdr positions)
    (let* ((open (car positions))
           (seps (butlast (cdr positions)))
           (layout (split-join-lisp--layout open))
           (prev open)
           (e 0)
           res)
      (save-excursion
        (dolist (sep seps)
          (goto-char (1+ prev))
          (skip-chars-forward " \t")
          (let ((break-p (if (consp layout)
                             (and (>= e (cdr layout))
                                  (cl-evenp (- e (cdr layout))))
                           (>= e layout))))
            (when (and break-p (not (eq (char-after) ?:)))
              (push sep res)))
          (setq prev sep)
          (cl-incf e)))
      (nreverse res))))

;;;; Premade language recipes

(defconst split-join--js-trailing-comma-types
  '("arguments" "formal_parameters" "object" "array"
    "object_pattern" "array_pattern" "named_imports" "export_clause")
  "Tree-sitter parent node types in JS/TS that accept trailing commas.")

(defun split-join--js-add-comma-p (open _close)
  "Avoid a trailing comma after a rest parameter or binding at OPEN."
  (or (not (member (split-join--ts-parent-type open)
                   '("formal_parameters" "array_pattern" "object_pattern")))
      ;; TypeScript nests rest patterns inside a required_parameter node.
      (not (treesit-search-subtree (treesit-node-parent (treesit-node-at open))
                                   "rest_pattern" nil nil 2))))

(defun split-join--js-remove-comma-p (open close)
  "Keep a final array hole in OPEN..CLOSE, even after a comment."
  (or (not (eq (char-after open) ?\[))
      (save-excursion
        (goto-char close)
        (skip-chars-backward " \t" open)
        (when (eq (char-before) ?,)
          (backward-char)
          (forward-comment (- (point-max)))
          (not (memq (char-before) '(?\[ ?,)))))))

(defun split-join--python-comma-p (open close)
  "Return non-nil if changing the comma in OPEN..CLOSE is safe.
Without a parser, restrict changes to clear list, set or dict literals.
In particular, a subscript or comprehension can look like a list."
  (if (split-join--ts-active-p)
      (member (split-join--ts-parent-type open)
              '("argument_list" "parameters" "list" "dictionary" "set"
                "import_from_statement"))
    (and (memq (char-after open) '(?\[ ?\{))
         (save-excursion
           (goto-char open)
           (skip-chars-backward " \t\n")
           (and (or (bobp) (memq (char-before) '(?= ?, ?: ?\( ?\[ ?\{)))
                (not (re-search-forward "\\_<for\\_>" close t)))))))

(defun split-join-recipe-lisp ()
  "Premade recipe for Emacs Lisp and other Lisp dialects."
  (list :brackets '((?\( . ?\)) (?\[ . ?\]))
        :exclude-pairs '((?\( . ?\)) (?\[ . ?\]))
        :separator "[ \t\n]+"
        :indent-function #'indent-region
        :split-pre (list #'split-join-lisp-break-positions)))

(defun split-join-recipe-js ()
  "Premade recipe for JavaScript, TypeScript, and JSX/TSX."
  (list :indent-function #'indent-region
        :split-post (list (split-join-gen-add-trailing-separator
                           :when #'split-join--js-add-comma-p
                           :parent-types split-join--js-trailing-comma-types))
        :join-post (list (split-join-gen-del-trailing-separator
                          :when #'split-join--js-remove-comma-p)
                         (split-join-gen-pad-brackets
                          :brackets '((?\{ . ?\}))))))

(defun split-join-recipe-json ()
  "Premade recipe for JSON (no trailing commas, padded objects)."
  (list :indent-function #'indent-region
        :join-post (list (split-join-gen-pad-brackets
                          :brackets '((?\{ . ?\}))))))

(defun split-join-recipe-python ()
  "Premade recipe for Python (preserves single-element tuple commas)."
  (list :indent-function #'indent-region
        :split-post (list (split-join-gen-add-trailing-separator
                           :when #'split-join--python-comma-p))
        :join-post (list (split-join-gen-del-trailing-separator
                          :when #'split-join--python-comma-p))))

(defun split-join-recipe-lua ()
  "Premade recipe for Lua (trailing commas and padding on tables only)."
  (list :indent-function #'indent-region
        :split-post (list (split-join-gen-add-trailing-separator
                           :parent-types '("table_constructor")
                           :fallback-brackets '((?\{ . ?\}))))
        :join-post (list (split-join-gen-del-trailing-separator
                          :brackets '((?\{ . ?\})))
                         (split-join-gen-pad-brackets
                          :brackets '((?\{ . ?\}))))))

(defun split-join-recipe-nix ()
  "Premade recipe for Nix (semicolon/comma attrsets, whitespace lists)."
  (list :brackets '((?\{ . ?\}) (?\[ . ?\]))
        :separator '((?\{ . "[;,]") (t . "[ \t\n]+"))
        :indent-offset 2
        :join-post (list (split-join-gen-pad-brackets
                          :brackets '((?\{ . ?\}) (?\[ . ?\]))))))

(defun split-join-recipe-cc ()
  "Premade recipe for C, C++, Rust, Go, and CSS (mode-native indentation)."
  (list :indent-function #'indent-region))

(defconst split-join--recipe-var-map
  '((:brackets        . split-join-brackets)
    (:separator       . split-join-separator)
    (:exclude-pairs   . split-join-exclude-pairs)
    (:indent-offset   . split-join-indent-offset)
    (:indent-function . split-join-indent-function)
    (:split-pre       . split-join-split-pre-functions)
    (:split-post      . split-join-split-post-functions)
    (:join-pre        . split-join-join-pre-functions)
    (:join-post       . split-join-join-post-functions))
  "Mapping from recipe plist keys to `split-join-*' option symbols.")

(defun split-join--merge-plists (base override)
  "Merge OVERRIDE plist keys on top of BASE plist, preserving explicit nils."
  (let ((out (copy-sequence base))
        (tail override))
    (while tail
      (let ((k (car tail))
            (v (cadr tail)))
        (unless (eq k :inherit)
          (setq out (plist-put out k v))))
      (setq tail (cddr tail)))
    out))

(defun split-join--resolve-recipe (recipe &optional seen)
  "Resolve RECIPE (function, plist with optional `:inherit', or nil) to plist.
SEEN guards against cyclic `:inherit' chains."
  (cond
   ((null recipe) nil)
   ((functionp recipe)
    (when (memq recipe seen)
      (error "Cyclic split-join recipe inheritance: %S" recipe))
    (split-join--resolve-recipe (funcall recipe) (cons recipe seen)))
   ((listp recipe)
    (let ((parent (plist-get recipe :inherit)))
      (if parent
          (split-join--merge-plists
           (split-join--resolve-recipe parent seen)
           recipe)
        recipe)))
   (t (error "Invalid split-join recipe: %S" recipe))))

(defun split-join--mode-recipe ()
  "Return the resolved recipe plist for the current buffer's major mode."
  (when split-join-use-mode-alist
    (cl-loop for (modes . recipe) in split-join-mode-alist
             when (if (listp modes)
                      (apply #'derived-mode-p modes)
                    (derived-mode-p modes))
             return (split-join--resolve-recipe recipe))))

(defun split-join--call-with-config (fn)
  "Call FN with matching mode recipe bound unless variables are buffer-local."
  (let* ((recipe (split-join--mode-recipe))
         vars vals)
    (when recipe
      (dolist (pair split-join--recipe-var-map)
        (let ((key (car pair))
              (var (cdr pair)))
          (when (and (plist-member recipe key)
                     (not (local-variable-p var)))
            (push var vars)
            (push (plist-get recipe key) vals)))))
    (cl-progv vars vals
      (funcall fn))))

;;;; Commands

(defun split-join--run-pipeline (fns positions)
  "Thread POSITIONS through each function in FNS."
  (dolist (fn fns positions)
    (setq positions (funcall fn positions))))

(defun split-join--interactive-region ()
  "Return (OPEN . CLOSE) from the active region or Evil visual selection.
Treats the selection as the full brackets (including delimiters).
Exits visual state or deactivates mark when used."
  (cond
   ((and (bound-and-true-p evil-local-mode)
         (fboundp 'evil-visual-state-p)
         (evil-visual-state-p))
    (let* ((m (mark t))
           (beg (min m (point)))
           (end (if evil-visual-region-expanded
                    (max beg (1- (max m (point))))
                  (max m (point)))))
      (when (eq evil-visual-selection 'line)
        (setq beg (save-excursion (goto-char beg) (line-beginning-position))
              end (save-excursion (goto-char (max beg end))
                                  (max beg (1- (line-end-position))))))
      (evil-exit-visual-state)
      (cons beg end)))
   ((use-region-p)
    (prog1 (cons (region-beginning)
                 (max (region-beginning) (1- (region-end))))
      (deactivate-mark)))))

;;;###autoload
(defun split-join-get-region ()
  "Return (OPEN . CLOSE) of the brackets `split-join-toggle' would act on.
Returns nil if no enclosing bracket pair is found around point."
  (split-join--call-with-config #'split-join--find-region))

(defun split-join--do-split (region)
  "Perform split on REGION using currently active configuration."
  (atomic-change-group
    (let* ((positions (split-join--run-pipeline
                       split-join-split-pre-functions
                       (split-join--split-positions region)))
           (closing (copy-marker (cdr region) t))
           marks)
      (unwind-protect
          (progn
            (setq marks (split-join--split-at-markers positions))
            (if (null marks)
                (progn
                  (message "split-join: nothing to split")
                  nil)
              (split-join--free
               (split-join--run-pipeline
                split-join-split-post-functions
                (append marks (list closing))))))
        (set-marker closing nil)
        (dolist (m marks)
          (when (markerp m) (set-marker m nil)))))))

(defun split-join--do-join (region)
  "Perform join on REGION using currently active configuration."
  (atomic-change-group
    (let* ((positions (split-join--run-pipeline
                       split-join-join-pre-functions
                       (split-join--join-positions region)))
           (closing (copy-marker (cdr region) t))
           marks)
      (unwind-protect
          (progn
            (setq marks (split-join--join-at-markers positions))
            (when marks
              (split-join--free
               (split-join--run-pipeline
                split-join-join-post-functions
                (append marks (list closing))))))
        (set-marker closing nil)
        (dolist (m marks)
          (when (markerp m) (set-marker m nil)))))))

;;;###autoload
(defun split-join-split (&optional region)
  "Split the arguments inside the brackets around point onto separate lines.
REGION is (OPEN . CLOSE), defaulting to the active selection or smallest
enclosing bracket pair.  Return the final positions, or nil."
  (interactive (list (split-join--interactive-region)))
  (split-join--call-with-config
   (lambda ()
     (when-let* ((region (or region (split-join--find-region))))
       (split-join--do-split region)))))

;;;###autoload
(defun split-join-join (&optional region)
  "Join the arguments inside the brackets around point onto a single line.
REGION is (OPEN . CLOSE), defaulting to the active selection or smallest
enclosing bracket pair.  Return the final positions, or nil."
  (interactive (list (split-join--interactive-region)))
  (split-join--call-with-config
   (lambda ()
     (when-let* ((region (or region (split-join--find-region))))
       (split-join--do-join region)))))

;;;###autoload
(defun split-join-toggle (&optional region)
  "Toggle the arguments around point between single-line and multiline.
See `split-join-split' for REGION."
  (interactive (list (split-join--interactive-region)))
  (split-join--call-with-config
   (lambda ()
     (let ((region (or region (split-join--find-region))))
       (cond
        ((null region)
         (message "split-join: no brackets around point"))
        ((split-join--same-line-p (car region) (cdr region))
         (split-join--do-split region))
        (t
         (split-join--do-join region)))))))

;; Make commands dot-repeatable under Evil when Evil is loaded.
(with-eval-after-load 'evil
  (dolist (cmd '(split-join-toggle split-join-split split-join-join))
    (evil-set-command-property cmd :repeat t)))

(provide 'split-join)
;;; split-join.el ends here
