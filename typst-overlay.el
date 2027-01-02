;;; typst-overlay.el --- Overlay Typst equations -*- lexical-binding: t; -*-

;; Author: Hesam Pakdaman <https://github.com/hesampakdaman>
;; Maintainer: Hesam Pakdaman <https://github.com/hesampakdaman>
;; Version: 0.12.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools
;; URL: https://github.com/hesampakdaman/typst-overlay
;; Assisted-by: Claude:claude-sonnet-4-6, Claude:claude-opus-5-5

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; typst-overlay renders Typst math equations as inline overlays.
;; Equations are compiled asynchronously to SVG with the `typst'
;; compiler, many per process, and displayed over the source text.
;; The overlay is hidden while point is inside an equation, so you can
;; edit the raw source, and restored when point leaves.
;;
;; Supported buffers: `typst-ts-mode' and `org-mode' (where $...$ is
;; treated as Typst math, with the #let code of the Typst export
;; blocks before it).  Both use the Typst tree-sitter grammar to find
;; equations.
;;
;; In Typst buffers, tables and CeTZ and Fletcher drawings are rendered
;; too.
;;
;; Usage:
;;
;;   M-x typst-overlay-mode          enable in the current buffer
;;   M-x typst-overlay-refresh       re-render overlays manually
;;   C-u M-x typst-overlay-refresh   compile every equation again
;;   M-x typst-overlay-clear-cache   delete all cached images
;;
;; To enable it in every such buffer, add to your init file:
;;
;;   (add-hook 'typst-ts-mode-hook #'typst-overlay-mode)
;;   (add-hook 'org-mode-hook #'typst-overlay-mode)
;;
;; Edited equations are rendered again once you stop typing; see
;; `typst-overlay-idle-refresh-delay'.
;;
;; With `flymake-mode' on, equations that fail to compile are reported
;; to Flymake, in org buffers by default; see
;; `typst-overlay-use-flymake'.
;;
;; Requires the `typst' executable on PATH and the Typst tree-sitter
;; grammar.  See `customize-group' `typst-overlay' for options.

;;; Code:
(require 'cl-lib)
(require 'seq)
(require 'project)
(require 'subr-x)
(require 'treesit)

(declare-function org-element-context "org-element" (&optional element))
(declare-function org-element-at-point "org-element" (&optional epom cached-only))
(declare-function org-element-type "org-element-ast" (node &optional anonymous))
(declare-function org-element-property "org-element-ast"
                  (property node &optional dflt force-undefer))
(declare-function flymake-make-diagnostic "flymake"
                  (locus beg end type text &optional data overlay-properties))
(declare-function flymake-diagnostics "flymake" (&optional beg end))
(declare-function flymake-start "flymake" (&optional deferred force))

(defvar flymake-mode)

(defvar typst-overlay-mode)

(defconst typst-overlay-version (package-get-version)
  "Version of typst-overlay, read from its Version header when loaded.")

;;;###autoload
(defun typst-overlay-version ()
  "Show and return the version of typst-overlay."
  (interactive)
  (message "typst-overlay %s" typst-overlay-version)
  typst-overlay-version)

;; customization
(defgroup typst-overlay nil
  "Render Typst math equations as overlays."
  :group 'tools
  :prefix "typst-overlay-")

(defcustom typst-overlay-scale 1.0
  "Size of rendered equations relative to the surrounding text.
At 1.0 the math is drawn at the same size as the text around it.
Equations follow that text's size, so they grow and shrink with
`text-scale-adjust' and are larger in larger faces, such as org
headings.  Changing it resizes the equations already shown."
  :type 'number
  :group 'typst-overlay)

(defcustom typst-overlay-cache-directory
  (expand-file-name "typst-overlay/"
                    (cond ((getenv "XDG_CACHE_HOME"))
                          ((and (eq system-type 'windows-nt) (getenv "LOCALAPPDATA")))
                          ((eq system-type 'darwin) "~/Library/Caches")
                          ((file-directory-p "~/.cache") "~/.cache")
                          (t user-emacs-directory)))
  "Directory where rendered equations are kept, as SVG files.
By default it is in the user's cache directory: $XDG_CACHE_HOME if
set, %LOCALAPPDATA% on Windows, ~/Library/Caches on macOS, or else
~/.cache, or failing that `user-emacs-directory'.
They are kept in a folder per folder of the files they were rendered
for, named after its path, so reopening a file shows them without
compiling again.  The directory is safe to delete at any time."
  :type 'directory
  :group 'typst-overlay
  :package-version '(typst-overlay . "0.7.0"))

(defcustom typst-overlay-cache-max-age 30
  "Days after which an image not shown is deleted from the cache.
Images are checked at most once a day, while Emacs is idle.  If nil,
they are never deleted."
  :type '(choice (const :tag "Never" nil)
                 (natnum :tag "Days"))
  :group 'typst-overlay
  :package-version '(typst-overlay . "0.7.0"))

(defvar typst-overlay-cache-dir-name nil)
(make-obsolete-variable 'typst-overlay-cache-dir-name
                        'typst-overlay-cache-directory "0.7.0")

(defcustom typst-overlay-max-active-compiles 8
  "Maximum number of concurrent Typst compilation processes.
Equations to render are spread evenly over this many processes, each
compiling its share in one batch.  A value below 1 counts as 1."
  :type '(restricted-sexp :tag "Processes"
                          :match-alternatives ((lambda (n) (and (natnump n) (> n 0)))))
  :group 'typst-overlay)

(defcustom typst-overlay-extra-prelude ""
  "Extra Typst code prepended to every rendered overlay element."
  :type 'string
  :group 'typst-overlay)

;; It runs only in the typst process, as the document's own code does.
;; Autoloaded, as .dir-locals.el is read before the package is loaded.
;;;###autoload
(put 'typst-overlay-extra-prelude 'safe-local-variable #'stringp)

(defcustom typst-overlay-idle-refresh-delay 0.25
  "Seconds Emacs must be idle after an edit before overlays refresh.
So equations are rendered again shortly after you stop typing.  If
nil, they are rendered again only by `typst-overlay-refresh', for
example on save with `typst-overlay-save-refresh'."
  :type '(choice (const :tag "Only when refreshed by hand" nil)
                 (number :tag "Seconds"))
  :group 'typst-overlay)

(defcustom typst-overlay-preview t
  "Whether to show the equation being edited rendered beside it.
While point is inside an equation, its source is shown instead of its
image.  If non-nil, the image is also shown after the equation, or
below it if the equation spans lines, and is updated as the equation
is rendered again; see `typst-overlay-idle-refresh-delay'."
  :type 'boolean
  :group 'typst-overlay)

(defface typst-overlay-preview
  '((((background dark))
     :foreground reset :box (:line-width (-1 . -1) :color "gray40"))
    (((background light))
     :foreground reset :box (:line-width (-1 . -1) :color "gray70"))
    (t :foreground reset :box (:line-width (-1 . -1))))
  "Face of the preview of the equation being edited.
See `typst-overlay-preview'.  Its box sets the preview apart from the
text, and its foreground is the color the equation is drawn in."
  :group 'typst-overlay)

(defcustom typst-overlay-system-fonts nil
  "Whether typst may use the fonts installed on the system.
If nil, it uses only the fonts it comes with, which include its
default math and text fonts, and those in `typst-overlay-font-paths'.
Looking through the system's fonts can take most of a second every
time typst starts, so turn this on only if a prelude sets a font
installed on the system, or add that font's folder to
`typst-overlay-font-paths' instead."
  :type 'boolean
  :group 'typst-overlay)

(defcustom typst-overlay-font-paths nil
  "Folders where typst looks for more fonts.
Unlike `typst-overlay-system-fonts', only these folders are searched,
which is fast when they hold few fonts."
  :type '(repeat directory)
  :group 'typst-overlay)

(defcustom typst-overlay-use-flymake 'org
  "Where to report equations that fail to compile to Flymake.
If `org', in org buffers only, where no language server checks the
math.  If t, also in Typst buffers.  If nil, nowhere.

Where it applies, `typst-overlay-mode' adds `typst-overlay-flymake' to
`flymake-diagnostic-functions', so the errors show up once
`flymake-mode' is on.  With Eglot, they are reported alongside its
language server's, which stops at the first error in the document;
an equation it also reports is then reported twice.  Takes effect
when `typst-overlay-mode' is turned on."
  :type '(choice (const :tag "In org buffers" org)
                 (const :tag "Everywhere" t)
                 (const :tag "Nowhere" nil))
  :group 'typst-overlay)

(defface typst-overlay-equation
  '((t :foreground reset))
  "Face rendered equations are shown in.
Their black is drawn in its foreground, by default that of the
`default' face, so they follow theme changes.  Without it, they would
take the face of the source text they cover, which a major mode may
dim, as `typst-ts-mode' does for the $ delimiters.  It sets only the
foreground, so equations keep the size of the text around them, as
in org headings."
  :group 'typst-overlay)

(defface typst-overlay-error
  ;; Dotted where supported, unlike the wavy underline of Flymake.
  `((t :underline (:style ,(if (>= emacs-major-version 30) 'dots 'line)
                   :color "Red1")))
  "Face for equations that failed to render.
Their error is shown by Flymake, if `flymake-mode' is on, or when
point enters them."
  :group 'typst-overlay)

;; constants / buffer-local state
(defconst typst-overlay--grammar-url "https://github.com/uben0/tree-sitter-typst"
  "Source of the Typst tree-sitter grammar.")

(defvar-local typst-overlay--active-overlay nil)
(defvar-local typst-overlay--records nil
  "The `typst-overlay-record' of every equation, in buffer order.
As of the last refresh.")
(defvar-local typst-overlay--artifact-cache nil)
(defvar-local typst-overlay--compile-queue nil)
(defvar-local typst-overlay--active-compiles 0)
(defvar-local typst-overlay--session 0
  "Incremented on teardown, so compiles started before it are ignored.")
(defvar-local typst-overlay--analyzer #'typst-overlay--analyze-typst
  "Function to analyze the current buffer.
Should return a `typst-overlay-analysis' struct.")

;; analyzer
(cl-defstruct typst-overlay-code-node
  beg
  end
  text
  name    ;; what it defines, if it is a #let of a single name, or nil
  scope)  ;; (BEG . END) of the content block it is in, or nil at top level

(defun typst-overlay--let-name (text)
  "Return the name that the code TEXT defines with #let, or nil.
It is nil for code that is no #let, and for one whose names are not
known, such as #let (a, b) = ..., or that defines none, #let _ = ....

A name in a script Emacs does not take for letters may be cut short.
As names are looked for as substrings, see
`typst-overlay--collect-prelude-code-nodes', it is still found."
  (when (string-match "\\`[ \t\n]*#let[ \t\n]+\\([[:alpha:]_][[:alnum:]_-]*\\)" text)
    (let ((name (match-string 1 text)))
      (unless (equal name "_")
        name))))

(defun typst-overlay--make-code-node (node &optional scope)
  "Return a `typst-overlay-code-node' for the tree-sitter NODE.
SCOPE is the tree-sitter `content' node NODE is in, if any."
  (let* ((beg (treesit-node-start node))
         (end (treesit-node-end node))
         (text (buffer-substring-no-properties beg end)))
    (make-typst-overlay-code-node
     :beg beg
     :end end
     :text text
     :name (typst-overlay--let-name text)
     :scope (and scope (cons (treesit-node-start scope)
                             (treesit-node-end scope))))))

(defun typst-overlay--enclosing-code (node)
  "Return the `code' node or content block that NODE is in, or nil.
The body of a section is a `content' node too, but a heading opens no
scope in Typst, so only `content' written as `[...]' counts."
  (let ((parent (treesit-node-parent node)))
    (while (and parent
                (not (pcase (treesit-node-type parent)
                       ("code" t)
                       ("content" (eq (char-after (treesit-node-start parent))
                                      ?\[)))))
      (setq parent (treesit-node-parent parent)))
    parent))

(defun typst-overlay--collect-code-nodes (captures)
  "Collect code nodes that sit in markup, in document order.
CAPTURES are those of `typst-overlay--query-nodes'.

They include every `code` node, but this includes code
nested in other code, such as `#x' in `#let f(x) = $#x$'.  We only
want code written directly in markup: at top level, or in a content
block like the `[...]' of `#enum.item[...]'.

To enforce this, we look at the first `code` node or content block
around each node.  If it is a `code` node, this node is nested and
skipped.  If it is a content block, that block is the node's scope: a
`#let' there is only visible inside it.

Remaining nodes are converted to `typst-overlay-code-node's and
returned in document order."
  (let (result)
    (dolist (cap (seq-filter (lambda (cap) (eq (car cap) 'code)) captures))
      (let* ((node (cdr cap))
             (parent (typst-overlay--enclosing-code node)))
        (unless (and parent (string= (treesit-node-type parent) "code"))
          (push (typst-overlay--make-code-node node parent) result))))
    (nreverse result)))

(cl-defstruct typst-overlay-render-node
  beg
  end
  text
  text-hash
  inner)     ;; for a table, a function returning the render nodes in it, which
             ;; are shown instead if it cannot be drawn.  To be called before
             ;; the buffer changes.

(defun typst-overlay--span-render-node (beg end)
  "Return a render node for the text from BEG to END."
  (let ((text (buffer-substring-no-properties beg end)))
    (make-typst-overlay-render-node :beg beg :end end
                                    :text text :text-hash (md5 text))))

(defun typst-overlay--make-render-node (node)
  "Return a `typst-overlay-render-node' for the tree-sitter NODE."
  (typst-overlay--span-render-node (treesit-node-start node)
                                   (treesit-node-end node)))

(defconst typst-overlay--drawing-packages
  '(("cetz" . "canvas") ("fletcher" . "diagram"))
  "Typst packages that draw: (PACKAGE . FUNCTION), FUNCTION being what draws.")

(defconst typst-overlay--drawing-results
  '((function . value) (table-function . table))
  "Kinds of names that stand for drawings: (KIND . RESULT).
KIND is that of a function that draws, and RESULT that of the drawing
it returns.  Tables have their own, as one that fails is not shown as
an error, see `typst-overlay-render-node-inner'.")

(defun typst-overlay--drawing-name-kind (name pos names)
  "Return what NAME stands for at POS, as far as drawings go.
That is a kind in `typst-overlay--drawing-results', or nil.
NAMES is from `typst-overlay--drawing-names'."
  (cl-loop for (other kind beg end) in names
           when (and (< beg pos end) (equal other name))
           return kind))

(defun typst-overlay--drawing-kind (node names)
  "Return what the expression NODE gives, as far as drawings go.
See `typst-overlay--drawing-name-kind', also for NAMES.  A call with
content after its arguments, as in canvas(...)[...], is a call of the
call before the content, so the name is that of the innermost."
  (let ((pos (treesit-node-start node))
        (call nil))
    (while (and node (equal (treesit-node-type node) "call"))
      (setq call t
            node (treesit-node-child-by-field-name node "item")))
    (when (and node (member (treesit-node-type node) '("ident" "field")))
      (let ((name (treesit-node-text node t)))
        (cond
         ((not call) (typst-overlay--drawing-name-kind name pos names))
         ((cdr (assq (typst-overlay--drawing-name-kind name pos names)
                     typst-overlay--drawing-results)))
         ;; diagram.with(...) is the function with some arguments set.
         ((string-suffix-p ".with" name)
          (car (assq (typst-overlay--drawing-name-kind
                      (string-remove-suffix ".with" name) pos names)
                     typst-overlay--drawing-results))))))))

(defun typst-overlay--scope-end (node)
  "Return where what the `code' node NODE defines is no longer visible.
That is the end of the content block or code it is in, or of the buffer."
  (let ((scope (typst-overlay--enclosing-code node)))
    (if scope (treesit-node-end scope) (1+ (point-max)))))

(defun typst-overlay--parameter-p (name pattern)
  "Return non-nil if NAME is a parameter of PATTERN, as in fig(x, y: 1)."
  (seq-some (lambda (parameter)
              (equal name
                     (treesit-node-text
                      (or (treesit-node-child-by-field-name parameter "field")
                          parameter)
                      t)))
            (treesit-node-children
             (car (last (treesit-node-children pattern t))) t)))

(defun typst-overlay--let-drawing (let names)
  "Return (NAME . KIND) for the `let' node LET, or nil.
NAME is what it defines, if that is a single name, and KIND what it
stands for, see `typst-overlay--drawing-name-kind'.  NAMES are those
defined before it."
  (let* ((pattern (treesit-node-child-by-field-name let "pattern"))
         (value (treesit-node-child-by-field-name let "value"))
         (kind (and value (typst-overlay--drawing-kind value names))))
    (pcase (treesit-node-type pattern)
      ("ident" (cons (treesit-node-text pattern t) kind))
      ;; #let fig(x) = diagram(...)
      ("call" (cons (treesit-node-text
                     (treesit-node-child-by-field-name pattern "item") t)
                    (and (rassq kind typst-overlay--drawing-results)
                         ;; In #let f(d) = d, the parameter is meant.
                         (not (typst-overlay--parameter-p
                               (car (split-string (treesit-node-text value t)
                                                  "[^[:alnum:]_-]"))
                               pattern))
                         (car (rassq kind typst-overlay--drawing-results))))))))

(defun typst-overlay--drawing-names (captures)
  "Return the names in the buffer that stand for drawings.
Each is (NAME KIND BEG END), the last defined first: between BEG and
END, NAME stands for KIND, see `typst-overlay--drawing-name-kind'.

They start with Typst's own `table': a table is drawn in the same way,
so here it counts as a drawing.  Then come the imports of
`typst-overlay--drawing-packages', whose functions are named as they
are called after them: \"cetz.canvas\" after
#import \"@preview/cetz:0.4.2\", and \"canvas\" after
#import \"@preview/cetz:0.4.2\": canvas.  Each #let that is directly a
drawing, or a function of one, adds its name, as in
#let fig(x) = canvas(...).  CAPTURES are those of
`typst-overlay--query-nodes'."
  (let ((names (mapcar (lambda (name)
                         (list name 'table-function 0 (1+ (point-max))))
                       '("table" "std.table")))
        modules)
    (pcase-dolist (`(,type . ,node) captures)
      (pcase type
        ('import
         (when-let* (((equal (treesit-node-type (treesit-node-parent node)) "code"))
                     (source (treesit-node-child-by-field-name node "import"))
                     (text (treesit-node-text source t))
                     ;; (MODULE . FUNCTION), of a package or a module of one
                     ;; imported before, as in #import cetz: canvas.
                     (drawing (if (string-match "\\`\"@[^/]+/\\([^:]+\\):" text)
                                  (assoc (match-string 1 text)
                                         typst-overlay--drawing-packages)
                                (assoc text modules))))
           (let ((function (cdr drawing))
                 (items (cdr (treesit-node-children node t)))
                 (module nil))
             (cl-flet ((add (name)
                         (push (list name 'function (treesit-node-end node)
                                     (typst-overlay--scope-end
                                      (treesit-node-parent node)))
                               names)))
               (if (null items)
                   (setq module (car drawing))
                 (dolist (item items)
                   (pcase (treesit-node-type item)
                     ("as" (setq module
                                 (treesit-node-text (treesit-node-child item 0 t) t)))
                     ("wildcard" (add function))
                     ;; One of NAME, NAME as OTHER, and MODULE.NAME.
                     ("binding"
                      (let* ((parts (treesit-node-children item t))
                             (as (car (last parts))))
                        (cond
                         ((not (equal (treesit-node-text (car parts) t) function)))
                         ((null (cdr parts)) (add function))
                         ((equal (treesit-node-type as) "as")
                          (add (treesit-node-text (treesit-node-child as 0 t) t)))))))))
               (when module
                 (push (cons module function) modules)
                 (add (concat module "." function)))))))
        ('code
         (when-let* ((let (treesit-node-child node 0 t))
                     ((equal (treesit-node-type let) "let"))
                     (drawing (typst-overlay--let-drawing let names))
                     ;; Others matter only if they hide a drawing's name.
                     ((or (cdr drawing) (assoc (car drawing) names))))
           (push (list (car drawing) (cdr drawing) (treesit-node-end node)
                       (typst-overlay--scope-end node))
                 names)))))
    names))

(defun typst-overlay--drawing-p (node names)
  "Return the kind of drawing NODE, a `code' node or an argument, is, or nil.
It is `value', or `table' for a table.  NAMES is from
`typst-overlay--drawing-names'."
  (let* ((node (if (equal (treesit-node-type node) "code")
                   (treesit-node-child node 0 t)
                 node))
         (kind (and node (typst-overlay--drawing-kind node names))))
    (and (rassq kind typst-overlay--drawing-results)
         kind)))

(defun typst-overlay--collect-render-nodes (captures first-error &optional names)
  "Collect the math, and the calls to draw, that should be rendered.

CAPTURES are those of `typst-overlay--query-nodes'.  Nodes at or after
FIRST-ERROR, the first parse error, are skipped.  NAMES are those of
`typst-overlay--drawing-names', if known.

They include every `math` node, and every `code` node and argument, of
which only drawings are considered, see `typst-overlay--drawing-p'.  All
can appear in normal document content and inside `code` blocks.  We only
want those that are part of rendered content.

For each node, we walk up its parent chain:

- If we encounter a `content` node first, we include it.
- If we encounter a `code` node first, we exclude it, unless it is an
  argument of a call written in markup, as in `#box($x$)' and
  `#figure(diagram($x$))': then there are only `call`, `group` and
  `tagged` nodes in between.
- If neither is found (unexpected/edge case), we include it by default.

This effectively selects what belongs to the document body rather than
programmatic code, whose variables may have no value until it runs.

Nodes in the body of a function or loop are excluded too, wherever it
is, as in `n => [$d_#n$]' or `#for i in xs [$i$]': its variables only
have values when the function is called, so they cannot be rendered on
their own.  Those are the `binder' captures, see
`typst-overlay--query-nodes'.

Nodes nested in others, as in `$ x #[where $y$] $' or
`#diagram($ A -> B $)', are excluded: they are drawn as part of the
outermost one."
  (let ((binders (mapcar (lambda (cap)
                           (cons (treesit-node-start (cdr cap))
                                 (treesit-node-end (cdr cap))))
                         (seq-filter (lambda (cap) (eq (car cap) 'binder)) captures)))
        (names (or names (typst-overlay--drawing-names captures)))
        ;; End of the last outermost node.  Captures are in document
        ;; order, so one that starts before it is nested in that node.
        (outer-end 0)
        result)
    (dolist (cap (seq-filter (lambda (cap)
                               (or (eq (car cap) 'math)
                                   (and (memq (car cap) '(code argument))
                                        (typst-overlay--drawing-p (cdr cap) names))))
                             captures))
      (let* ((node (cdr cap))
             (node-beg (treesit-node-start node))
             (parent (treesit-node-parent node))
             (argument (not (eq (car cap) 'code)))
             (include nil)
             (done nil))
        (when (and (>= node-beg outer-end)
                   ;; Math in an argument that is left out may be drawn.
                   (or (eq (car cap) 'argument)
                       (setq outer-end (treesit-node-end node)))
                   (or (null first-error) (< node-beg first-error)))
          ;; Walk up to decide whether this node lives in `content`
          ;; or is an argument (include), or is in other `code` (exclude).
          (while (and parent (not done))
            (pcase (treesit-node-type parent)
              ("content"
               (setq include t)
               (setq done t))
              ("code"
               (setq include argument)
               (setq done t))
              ((or "call" "group" "tagged"))
              (_ (setq argument nil)))
            (setq parent (treesit-node-parent parent)))
          (when (and (or include (not done))
                     ;; Comparing with the few binders is much faster than
                     ;; walking up to the root from every node.
                     (not (seq-some (lambda (binder)
                                      (and (< (car binder) node-beg)
                                           (<= (treesit-node-end node) (cdr binder))))
                                    binders)))
            (setq outer-end (treesit-node-end node))
            (let ((render-node (typst-overlay--make-render-node node)))
              (when (and (not (eq (car cap) 'math))
                         (eq (typst-overlay--drawing-p node names) 'table))
                (setf (typst-overlay-render-node-inner render-node)
                      (lambda ()
                        (typst-overlay--collect-render-nodes
                         (typst-overlay--captures-inside node captures)
                         first-error names))))
              (push render-node result))))))
    (nreverse result)))

(defun typst-overlay--captures-inside (node captures)
  "Return those of CAPTURES inside NODE, without NODE itself."
  (let ((beg (treesit-node-start node))
        (end (treesit-node-end node)))
    (seq-filter (lambda (cap)
                  (and (< beg (treesit-node-start (cdr cap)))
                       (<= (treesit-node-end (cdr cap)) end)))
                captures)))

(defun typst-overlay--add-broken (nodes broken)
  "Return render NODES and those of the equations BROKEN, in order.
BROKEN are (BEG . END) spans.  Those inside one of NODES are left out,
but are among its inner nodes if it is a table."
  (dolist (node nodes)
    (when-let* ((inner (typst-overlay-render-node-inner node))
                (inside (seq-filter
                         (lambda (span)
                           (< (typst-overlay-render-node-beg node) (car span)
                              (typst-overlay-render-node-end node)))
                         broken)))
      (setf (typst-overlay-render-node-inner node)
            (lambda () (typst-overlay--add-broken (funcall inner) inside)))))
  (typst-overlay--sort-render-nodes
   (append nodes
           (cl-loop for (beg . end) in broken
                    unless (seq-some (lambda (node)
                                       (< (typst-overlay-render-node-beg node) beg
                                          (typst-overlay-render-node-end node)))
                                     nodes)
                    collect (typst-overlay--span-render-node beg end)))))

(defun typst-overlay--sort-render-nodes (nodes)
  "Sort render NODES by buffer position."
  (sort nodes
        (lambda (a b)
          (< (typst-overlay-render-node-beg a)
             (typst-overlay-render-node-beg b)))))

(cl-defstruct typst-overlay-analysis
  code-nodes
  render-nodes
  unfinished)  ;; (BEG . END) regions whose math may be missing or misread

(defun typst-overlay--query-nodes (root)
  "Return the nodes under ROOT that matter, as query captures.
Those are its `code', `math' and `import' nodes, and these two:
An argument is a call or name passed to a function, as in `f(g(x), a: y)'.
A binder binds variables for the code in its body: a function, written
as `x => ...' or `#let f(x) = ...', or a `for' or `while' loop.  All
are found in one pass, as each query walks the whole tree."
  (treesit-query-capture root '((code) @code (math) @math (import) @import
                                (group [(call) (ident)] @argument)
                                (tagged field: (_) [(call) (ident)] @argument)
                                (lambda) @binder (for) @binder (while) @binder
                                (let pattern: (call)) @binder)))

(defun typst-overlay--first-error (root)
  "Return the start of the first parse error under ROOT, or nil."
  (let ((captures (and (treesit-node-check root 'has-error)
                       (treesit-query-capture root '((ERROR) @error)))))
    (and captures
         (apply #'min (mapcar (lambda (cap) (treesit-node-start (cdr cap)))
                              captures)))))

(defun typst-overlay--analyze-typst ()
  "Analyze the current Typst buffer using tree-sitter.
Return a `typst-overlay-analysis' with its code nodes and render nodes.

A syntax error in one equation usually makes tree-sitter give up on
the rest of the document, or read the rest of the document as part of
it, see `typst-overlay--swallowed-dollar'.  So when the buffer has
either, it is parsed again with its broken equations blanked out, see
`typst-overlay--repair-parse'.  If that leaves errors, as while a call
or an equation is being typed, the whole buffer is unfinished: they may
start anywhere before the first.  The broken equations are returned too,
so they are compiled and underlined with their error, except those in
a drawing, which then fails as a whole."
  (let* ((root (treesit-parser-root-node (treesit-parser-create 'typst)))
         (captures (typst-overlay--query-nodes root))
         (first-error (typst-overlay--first-error root))
         (repair (and (or first-error (typst-overlay--first-swallowed captures))
                      (typst-overlay--repair-parse)))
         (root (if repair (car repair) root))
         (captures (if repair (typst-overlay--query-nodes root) captures))
         (first-error (if repair (typst-overlay--first-error root) first-error))
         (render-nodes (typst-overlay--collect-render-nodes captures first-error)))
    (make-typst-overlay-analysis
     :code-nodes (typst-overlay--collect-code-nodes captures)
     :render-nodes (typst-overlay--add-broken render-nodes (cdr repair))
     :unfinished (and first-error (list (cons (point-min) (point-max)))))))

(defvar typst-overlay--repair-buffer nil
  "Hidden buffer holding a copy of a Typst buffer being repaired.")

(defun typst-overlay--repair-parse ()
  "Parse a copy of the current buffer with broken equations blanked out.
Return (ROOT . BROKEN): ROOT is the root node of the repaired copy,
whose positions match the buffer, and BROKEN the (BEG . END) spans
of the equations that were blanked out.

Starting at the first parse error, or the first equation that
swallowed a $, the first unescaped $ that does not start clean math is
paired with the next one, as in org buffers, and blanked out with
spaces, keeping positions.  Dollar signs in
comments, strings and raw text are skipped; the grammar still finds
those inside parse errors.  This repeats until the copy parses, or
no equation is to blame, such as for an error in code."
  (let ((text (save-restriction
                (widen)
                (buffer-substring-no-properties (point-min) (point-max)))))
    (with-current-buffer (typst-overlay--parse-buffer
                          'typst-overlay--repair-buffer " *typst-overlay-repair*")
      (erase-buffer)
      (insert text)
      (let (broken span)
        (while (setq span (typst-overlay--blank-broken-math
                           (typst-overlay--first-problem
                            (treesit-buffer-root-node 'typst))))
          (push span broken))
        (cons (treesit-buffer-root-node 'typst) (nreverse broken))))))

(defconst typst-overlay--literal-node-types
  '("comment" "string" "raw_span" "raw_blck")
  "Typst node types whose dollar signs are not math.")

(defun typst-overlay--literal-p (pos)
  "Return non-nil if POS is in a comment, string or raw text."
  (let ((node (treesit-node-at pos 'typst)))
    (while (and node (not (member (treesit-node-type node)
                                  typst-overlay--literal-node-types)))
      (setq node (treesit-node-parent node)))
    node))

(defun typst-overlay--swallowed-dollar (node)
  "Return the position of a $ math NODE swallowed, or nil.
Typst ends math at the next unescaped $, but the tree-sitter grammar
lets a trailing operator take it as an operand: in $E_$, the
subscript is the closing $, and the math goes on to the next $ in the
document.  Such math has a $ inside that is not escaped, not in a
string, raw text or comment, and not where math nested in it starts
or ends, as in $#table($x$)$.  NODE is in the current buffer."
  (let ((beg (treesit-node-start node))
        (end (treesit-node-end node)))
    ;; Most math has no $ inside: check that first, without copying it.
    (when (save-excursion
            (goto-char (1+ beg))
            (search-forward "$" (1- end) t))
      (let ((nested (mapcan (lambda (cap)
                              (unless (treesit-node-eq (cdr cap) node)
                                (list (treesit-node-start (cdr cap))
                                      (1- (treesit-node-end (cdr cap))))))
                            (treesit-query-capture node '((math) @math)))))
        (save-excursion
          (goto-char (1+ beg))
          (catch 'found
            (while (search-forward "$" (1- end) t)
              (let ((pos (1- (point))))
                (unless (or (memq pos nested)
                            (typst-overlay--escaped-p pos)
                            (typst-overlay--literal-p pos))
                  (throw 'found pos))))))))))

(defun typst-overlay--first-swallowed (captures)
  "Return the start of the first math in CAPTURES that swallowed a $.
See `typst-overlay--swallowed-dollar'.  CAPTURES are those of
`typst-overlay--query-nodes', in document order."
  (seq-some (lambda (cap)
              (and (eq (car cap) 'math)
                   (typst-overlay--swallowed-dollar (cdr cap))
                   (treesit-node-start (cdr cap))))
            captures))

(defun typst-overlay--first-problem (root)
  "Return where the first broken equation under ROOT may start, or nil.
That is the first parse error or the first math that swallowed a $,
whichever comes first."
  (let ((positions (delq nil (list (typst-overlay--first-error root)
                                   (typst-overlay--first-swallowed
                                    (typst-overlay--query-nodes root))))))
    (and positions (apply #'min positions))))

(defun typst-overlay--blank-broken-math (error)
  "Blank out the first broken equation from the parse ERROR, a position.
Return its (BEG . END) span, or nil if ERROR is nil or no broken
equation follows it."
  (when error
    (save-excursion
      (goto-char error)
      (catch 'found
        (while (search-forward "$" nil t)
          (let* ((beg (1- (point)))
                 (limit (typst-overlay--paragraph-end))
                 (candidate (and (not (typst-overlay--escaped-p beg))
                                 (not (typst-overlay--literal-p beg))))
                 (clean (and candidate (typst-overlay--math-end beg limit)))
                 (end (and candidate (not clean)
                           (typst-overlay--find-closing limit))))
            (cond
             ;; Skip clean math whole, so its closing $ is not taken
             ;; for an opening one.
             (clean (goto-char clean))
             (end
              (let ((original (buffer-substring beg end)))
                (delete-region beg end)
                (insert (replace-regexp-in-string "[^\n]" " " original))
                (throw 'found (cons beg end))))
             (t (goto-char (1+ beg))))))))))

(defconst typst-overlay--org-code-types
  '(src-block example-block export-block fixed-width comment comment-block
    code verbatim inline-src-block keyword)
  "Org element types whose contents are never treated as math.")

(defun typst-overlay--escaped-p (pos)
  "Return non-nil if the character at POS is escaped by a backslash.
A character is escaped when preceded by an odd number of backslashes."
  (save-excursion
    (goto-char pos)
    (cl-oddp (- pos (progn (skip-chars-backward "\\\\") (point))))))

(defun typst-overlay--paragraph-end ()
  "Return the end of the paragraph at point.
The paragraph ends at the next blank line or org heading."
  (save-excursion
    (if (re-search-forward "\n[ \t]*\n\\|\n\\*+ " nil t)
        (match-beginning 0)
      (point-max))))

(defun typst-overlay--paragraph-start ()
  "Return the start of the paragraph at point.
See `typst-overlay--paragraph-end'."
  (save-excursion
    (if (re-search-backward "^[ \t]*\n\\|^\\*+ " nil t)
        (match-beginning 0)
      (point-min))))

(defvar typst-overlay--math-parse-buffer nil
  "Hidden buffer reused to parse candidate equations on their own.
Reusing one buffer and parser is several times faster than
`treesit-parse-string', which creates both on every call.")

(defun typst-overlay--parse-buffer (var name)
  "Return the hidden Typst buffer kept in VAR, creating it if needed.
A new one is named NAME and has a Typst parser."
  (unless (buffer-live-p (symbol-value var))
    (set var (generate-new-buffer name t))
    (with-current-buffer (symbol-value var)
      (buffer-disable-undo)
      (treesit-parser-create 'typst)))
  (symbol-value var))

(defun typst-overlay--math-end (beg limit)
  "Return the end of the Typst math starting at BEG, or nil.
The text from BEG to LIMIT is parsed with the Typst tree-sitter
grammar, so nested math such as $#table($x$)$ is handled.  Return
nil if no math starts at BEG, or it does not parse cleanly or swallowed
a $, see `typst-overlay--swallowed-dollar'."
  (let ((text (buffer-substring-no-properties beg limit)))
    (with-current-buffer (typst-overlay--parse-buffer
                          'typst-overlay--math-parse-buffer " *typst-overlay-parse*")
      (erase-buffer)
      (insert text)
      (let ((node (treesit-node-descendant-for-range
                   (treesit-buffer-root-node 'typst) 1 2)))
        (while (and node (not (equal (treesit-node-type node) "math")))
          (setq node (treesit-node-parent node)))
        (when (and node
                   (= (treesit-node-start node) 1)
                   (not (treesit-node-check node 'has-error))
                   (not (typst-overlay--swallowed-dollar node)))
          (+ beg (1- (treesit-node-end node))))))))

(defun typst-overlay--org-in-code-p (pos)
  "Return non-nil if POS is inside an org code or verbatim element."
  (save-excursion
    (goto-char pos)
    (memq (org-element-type (org-element-context))
          typst-overlay--org-code-types)))

(defun typst-overlay--find-closing (limit)
  "Return the position after the next unescaped $ before LIMIT, or nil.
Search from point."
  (catch 'found
    (while (search-forward "$" limit t)
      (unless (typst-overlay--escaped-p (1- (point)))
        (throw 'found (point))))))

(defun typst-overlay--move-code-node (code-node offset)
  "Move CODE-NODE, and its scope if it has one, by OFFSET characters."
  (cl-incf (typst-overlay-code-node-beg code-node) offset)
  (cl-incf (typst-overlay-code-node-end code-node) offset)
  (when-let* ((scope (typst-overlay-code-node-scope code-node)))
    (setf (typst-overlay-code-node-scope code-node)
          (cons (+ (car scope) offset) (+ (cdr scope) offset))))
  code-node)

(defun typst-overlay--org-code-nodes ()
  "Return the code nodes of the org buffer's Typst export blocks.
Those are written between #+begin_export typst and #+end_export.
Each block's contents are parsed with the Typst tree-sitter grammar,
and their code nodes placed where they are in the buffer, so an
equation gets the #let, #import and #set math code it needs of the
blocks before it as its prelude, as in a Typst file."
  (let ((case-fold-search t)
        code-nodes)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*#\\+begin_export[ \t]+typst[ \t]*$" nil t)
        (let ((element (org-element-at-point)))
          (when (and (eq (org-element-type element) 'export-block)
                     (equal (org-element-property :type element) "TYPST"))
            (let* ((beg (line-beginning-position 2))
                   (end (save-excursion
                          (goto-char (org-element-property :end element))
                          (re-search-backward "^[ \t]*#\\+end_export" beg t)))
                   (text (and end (buffer-substring-no-properties beg end))))
              (when text
                (with-current-buffer (typst-overlay--parse-buffer
                                      'typst-overlay--math-parse-buffer
                                      " *typst-overlay-parse*")
                  (erase-buffer)
                  (insert text)
                  (dolist (code-node (typst-overlay--collect-code-nodes
                                      (typst-overlay--query-nodes
                                       (treesit-buffer-root-node 'typst))))
                    (push (typst-overlay--move-code-node code-node (1- beg))
                          code-nodes)))))))))
    (nreverse code-nodes)))

(defun typst-overlay--analyze-org ()
  "Collect $...$ spans in an org buffer as Typst math.

Follows Typst's delimiter rules rather than org's LaTeX ones: each
unescaped dollar sign may start Typst math, and where it ends is
decided by the Typst tree-sitter grammar.  So math may be written
with or without surrounding whitespace (Typst decides inline vs.
display from it) and may nest, as in $#table($x$)$.  Write \\$ for a
literal dollar sign.

If the grammar finds no math at a dollar sign, for example because
the math has a syntax error, it is paired with the next unescaped
dollar sign instead.  The span is then compiled like any other, so
its syntax error is reported and underlined.

Math may cross lines but not the end of a paragraph (a blank line
or heading), so a stray dollar sign cannot swallow the rest of the
buffer.  Spans in code, verbatim and src blocks are skipped, as are
empty spans and spans whose closing $ is followed by a digit, so
that prose like \"$5 and $10\" is left alone.

A paragraph with a dollar sign left over is unfinished: it may be the
last one, but it may also be that of an equation being typed, which
took the opening $ of the next one.

Preludes come from Typst export blocks, see
`typst-overlay--org-code-nodes'."
  (let (render-nodes unfinished)
    (save-excursion
      (goto-char (point-min))
      (while (search-forward "$" nil t)
        (let* ((beg (1- (point)))
               (limit (typst-overlay--paragraph-end))
               (line-end (min limit (line-end-position)))
               (end (and (not (typst-overlay--escaped-p beg))
                         ;; Most math ends on its line: parse only that
                         ;; first, as parsing to the end of a long
                         ;; paragraph, such as a table, from every $
                         ;; grows with the square of its length.
                         (or (typst-overlay--math-end beg line-end)
                             (and (< line-end limit)
                                  (typst-overlay--math-end beg limit))
                             (save-excursion
                               (typst-overlay--find-closing limit))))))
          (if (and end
                   (> (- end beg) 2)
                   (not (memq (char-after end)
                              '(?0 ?1 ?2 ?3 ?4 ?5 ?6 ?7 ?8 ?9)))
                   (not (typst-overlay--org-in-code-p beg)))
              (progn
                (push (typst-overlay--span-render-node beg end) render-nodes)
                (goto-char end))
            (unless (or end
                        (typst-overlay--escaped-p beg)
                        (typst-overlay--org-in-code-p beg))
              (push (cons (typst-overlay--paragraph-start) limit) unfinished))
            ;; Not math: treat the opening $ as literal and move on.
            (goto-char (1+ beg))))))
    (make-typst-overlay-analysis
     :code-nodes (typst-overlay--org-code-nodes)
     :render-nodes (nreverse render-nodes)
     :unfinished unfinished)))

;; snapshot
(cl-defstruct typst-overlay-element
  beg
  end
  text
  prelude-text
  prelude-hash
  cache-key
  table)       ;; non-nil for a table, see `typst-overlay--undrawable'

(defconst typst-overlay--render-version "2"
  "Version of how equations are compiled, part of every cache key.
Changing it renders cached equations again, for changes that make
their images differ, such as writing their depth to the SVG.")

(defvar typst-overlay--typst-version-line nil
  "What `typst --version' printed, or nil if not asked yet.")

(defun typst-overlay--typst-version ()
  "Return what `typst --version' prints, asking once a session.
It is asked again after a forced `typst-overlay-refresh'.
Part of every cache key, so equations are compiled again after typst
is upgraded, whose images may differ.  It includes the commit, which
changes with every build of typst from source."
  (or typst-overlay--typst-version-line
      (setq typst-overlay--typst-version-line
            (or (and (executable-find "typst")
                     (car (process-lines-ignore-status "typst" "--version")))
                ""))))

(defun typst-overlay--make-element (render-node prelude-code-nodes &optional preludes)
  "Build an element from RENDER-NODE and PRELUDE-CODE-NODES.
The cache key also covers `typst-overlay-extra-prelude' and the files
it imports, the fonts typst may use, the version of typst and
`typst-overlay--render-version'.

PRELUDES, if non-nil, is a hash table from `typst-overlay--prelude-table'
that keeps each prelude's text and hash, so a prelude shared by many
render nodes is built and hashed once."
  (pcase-let* ((preludes (or preludes (typst-overlay--prelude-table)))
               (`(,prelude-text . ,prelude-hash)
                (typst-overlay--prelude prelude-code-nodes preludes))
               (cache-key (md5 (concat (typst-overlay-render-node-text-hash render-node)
                                       prelude-hash
                                       (md5 (concat typst-overlay-extra-prelude
                                                    (typst-overlay--imports-hash
                                                     typst-overlay-extra-prelude
                                                     preludes)))
                                       typst-overlay--render-version
                                       (typst-overlay--typst-version)
                                       ;; The files a drawing reads.
                                       (let ((text (typst-overlay-render-node-text
                                                    render-node)))
                                         (unless (string-prefix-p "$" text)
                                           (typst-overlay--imports-hash
                                            text preludes)))
                                       ;; Only when changed, so images cached
                                       ;; before these options stay valid.
                                       (and (or typst-overlay-system-fonts
                                                typst-overlay-font-paths)
                                            (md5 (string-join (typst-overlay--font-args)
                                                              "\0")))))))
    (make-typst-overlay-element
     :beg (typst-overlay-render-node-beg render-node)
     :end (typst-overlay-render-node-end render-node)
     :text (typst-overlay-render-node-text render-node)
     :prelude-text prelude-text
     :prelude-hash prelude-hash
     :cache-key cache-key
     :table (and (typst-overlay-render-node-inner render-node) t))))

(defun typst-overlay--prelude-table ()
  "Return an empty table for `typst-overlay--prelude'.
It also keeps the hashes of the files the preludes import, by their
path, so each is read once."
  (make-hash-table :test #'equal))

(defun typst-overlay--prelude (code-nodes preludes)
  "Return (TEXT . HASH) of the prelude made of CODE-NODES.
PRELUDES is a table from `typst-overlay--prelude-table' to look it
up in, or store it in.  HASH also covers the files TEXT imports, so
equations are rendered again when one of them changes."
  (let ((key (mapcar #'typst-overlay-code-node-beg code-nodes)))
    (or (gethash key preludes)
        (let ((text (typst-overlay--build-prelude-text code-nodes)))
          (puthash key
                   (cons text (md5 (concat text (typst-overlay--imports-hash
                                                 text preludes))))
                   preludes)))))

(defconst typst-overlay--import-regexp
  "^[ \t]*#\\(?:import\\|include\\)[ \t]+\"\\([^\"]*\\)\""
  "Regexp matching a top-level #import or #include of a file.
Its first group is the path, as written.")

(defconst typst-overlay--path-regexp
  (concat typst-overlay--import-regexp
          "\\|\\_<\\(?:image\\|read\\|csv\\|json\\|yaml\\|toml\\|xml\\|cbor\\)"
          ;; The path may come after other arguments.
          "(\\(?:[^()\"]*,\\)?[ \t\n]*\"\\([^\"]*\\)\"")
  "Regexp matching code that names a file to read.
Its first group is the path of an import, and its second that of an
image or data.")

(defun typst-overlay--imports-hash (text files)
  "Return a hash of the files TEXT names, or \"\" if none.
Those are the files in its #import and #include lines, and in calls
such as image(\"a.png\") and csv(\"a.csv\"), not the files they import
in turn, nor packages.  Relative paths are from the
buffer's folder, absolute ones from its project's root.  FILES is a
table from `typst-overlay--prelude-table' keeping each file's hash."
  (let ((start 0) hashes)
    (while (string-match typst-overlay--path-regexp text start)
      (setq start (match-end 0))
      (let ((path (or (match-string 1 text) (match-string 2 text)))
            (import (match-beginning 1)))
        (unless (string-prefix-p "@" path)
          (let ((file (if (string-prefix-p "/" path)
                          (expand-file-name
                           (substring path 1)
                           (or (gethash :root files)
                               (puthash :root (typst-overlay--project-root
                                               (typst-overlay--buffer-dir))
                                        files)))
                        (expand-file-name path (typst-overlay--buffer-dir)))))
            (push (or (gethash file files)
                      (puthash file
                               (if import
                                   (typst-overlay--file-hash file)
                                 (typst-overlay--file-stamp file))
                               files))
                  hashes)))))
    (if hashes
        (md5 (apply #'concat (nreverse hashes)))
      "")))

(defun typst-overlay--file-hash (file)
  "Return a hash of FILE's contents, or \"none\" if it cannot be read."
  (if (and (file-regular-p file) (file-readable-p file))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file)
        (md5 (current-buffer)))
    "none"))

(defun typst-overlay--file-stamp (file)
  "Return the size and time of change of FILE as a string, or \"none\".
Images and data may be too large to read at every refresh."
  (let ((attributes (file-attributes file)))
    (if attributes
        (format "%s %s" (file-attribute-size attributes)
                (float-time (file-attribute-modification-time attributes)))
      "none")))

(defun typst-overlay--buffer-dir ()
  "Return the folder of the buffer's file, or for buffers without one, its own.
Relative #import paths are from there."
  (expand-file-name (if buffer-file-name
                        (file-name-directory buffer-file-name)
                      default-directory)))

(defun typst-overlay--build-prelude-text (code-nodes)
  "Return the full prelude source for CODE-NODES."
  (mapconcat #'typst-overlay-code-node-text code-nodes "\n\n"))

(defconst typst-overlay--set-table-regexp
  "\\`[ \t\n]*#set[ \t\n]+table[.(]"
  "Regexp matching a #set rule for tables or their parts.")

(defun typst-overlay--collect-prelude-code-nodes (render-node code-nodes)
  "Return the CODE-NODES that are in RENDER-NODE's prelude.
CODE-NODES are those that satisfy `typst-overlay--prelude-code-node-p'.
One contributes to the prelude if:
- it appears before the render node in the buffer,
- the render node is within its scope, if it has one, and
- the render node uses the name it defines, directly or through other
  code in the prelude, or it is not known to define a name, as
  #import and #set, and
- it is not a #set table rule, or the render node is no equation.

So editing a definition compiles only the equations using it.  A name
counts as used wherever its text occurs, even in a longer name: in
math, $f_norm$ and $norm-x$ both use `norm'.  That may keep code that
is not needed, but never leaves out code that is.

The result is returned in document order."
  (let* ((render-beg (typst-overlay-render-node-beg render-node))
         (texts (list (typst-overlay-render-node-text render-node)))
         (equation (string-prefix-p "$" (car texts)))
         result)
    ;; From last to first, as code only sees the definitions before it.
    (dolist (code-node (reverse code-nodes))
      (when (and (< (typst-overlay-code-node-beg code-node) render-beg)
                 (let ((scope (typst-overlay-code-node-scope code-node)))
                   (or (null scope) (< render-beg (cdr scope))))
                 (let ((name (typst-overlay-code-node-name code-node)))
                   (or (null name)
                       ;; Not `seq-some', which is slow to call this often.
                       (cl-loop for text in texts
                                thereis (string-search name text))))
                 (not (and equation
                           (string-match-p
                            typst-overlay--set-table-regexp
                            (typst-overlay-code-node-text code-node)))))
        (push (typst-overlay-code-node-text code-node) texts)
        (push code-node result)))
    result))

(defun typst-overlay--prelude-code-node-p (code-node)
  "Return non-nil if CODE-NODE is a #let, #import, #set math or table rule.
Not an #include, which defines no names but would draw its file into
every equation, nor a call of a function whose name starts with one,
such as #lettuce, which would draw its content.

The #set rules are those for functions in `math', such as
#set math.mat(delim: \"[\"), except math.equation, whose numbering
would be drawn next to every display equation, and those for tables."
  (let ((text (typst-overlay-code-node-text code-node)))
    (or (string-match-p "\\`[ \t\n]*#\\(?:let\\|import\\)\\(?:[^[:alnum:]_-]\\|\\'\\)"
                        text)
        (string-match-p typst-overlay--set-table-regexp text)
        (and (string-match "\\`[ \t\n]*#set[ \t\n]+math\\.\\([[:alnum:]_-]+\\)" text)
             (not (equal (match-string 1 text) "equation"))))))

(defvar typst-overlay--undrawable (make-hash-table :test #'equal)
  "Cache keys of the tables that could not be drawn, with value t.
Much in a table may only work in the whole document, such as an
acronym defined by a call before it, so an error would often not be
the user's.  The source is shown instead, with the equations in it
rendered, which show their own errors.  Emptied by a forced
`typst-overlay-refresh'.")

(defun typst-overlay--snapshot (analysis)
  "Return the elements for ANALYSIS, in document order.
Each render node becomes an element paired with its prelude code.  A
table in `typst-overlay--undrawable' is replaced by what is in it."
  (let* ((code-nodes (typst-overlay-analysis-code-nodes analysis))
         (render-nodes (typst-overlay-analysis-render-nodes analysis))
         ;; Once, rather than for every render node.
         (prelude-code-nodes (seq-filter #'typst-overlay--prelude-code-node-p
                                         code-nodes))
         (preludes (typst-overlay--prelude-table))
         elements)
    (cl-labels ((add (render-node)
                  (let ((element (typst-overlay--make-element
                                  render-node
                                  (typst-overlay--collect-prelude-code-nodes
                                   render-node prelude-code-nodes)
                                  preludes)))
                    (if (and (typst-overlay-element-table element)
                             (gethash (typst-overlay-element-cache-key element)
                                      typst-overlay--undrawable))
                        (mapc #'add (funcall (typst-overlay-render-node-inner
                                              render-node)))
                      (push element elements)))))
      (mapc #'add render-nodes))
    (nreverse elements)))

;; reconcile
(cl-defstruct typst-overlay-artifact
  cache-key    ;; string: render identity
  svg-path)    ;; string: path to rendered svg

(defun typst-overlay--artifact-live-p (artifact)
  "Return non-nil if ARTIFACT's SVG is still on disk.
The cache folder may be deleted while overlays are shown."
  (and artifact
       (file-exists-p (typst-overlay-artifact-svg-path artifact))))

;; An equation's identity is its overlay, which Emacs moves with the
;; text.  A refresh finds each equation's record by where the overlay
;; is by then, so equations that only moved need nothing done.
(cl-defstruct typst-overlay-record
  element      ;; typst-overlay-element, with the position it was found at
  state        ;; 'unstarted 'compiling 'visible 'failed
  overlay      ;; Emacs overlay over it, deleted once its image is outdated
  known)       ;; non-nil once found outside unfinished text

(defun typst-overlay--make-artifact-cache ()
  "Return an empty artifact cache."
  (make-hash-table :test #'equal))

(defun typst-overlay--load-artifact-cache ()
  "Populate artifact cache from SVG files already on disk."
  (let ((cache-dir (typst-overlay--cache-dir)))
    (when (file-directory-p cache-dir)
      (dolist (svg-path (directory-files cache-dir t "\\.svg\\'"))
        (let ((cache-key (file-name-base svg-path)))
          (puthash cache-key
                   (make-typst-overlay-artifact
                    :cache-key cache-key
                    :svg-path svg-path)
                   typst-overlay--artifact-cache))))))

(defun typst-overlay--ensure-runtime ()
  "Create the artifact cache if it does not exist yet."
  (unless typst-overlay--artifact-cache
    (setq typst-overlay--artifact-cache
          (typst-overlay--make-artifact-cache))
    (typst-overlay--load-artifact-cache)))

(defun typst-overlay--match-records (elements records)
  "Match ELEMENTS to the RECORDS already over them.
Return (MATCHES . UNMATCHED): the record of each element, in order, or
nil if it needs a new one, and the other records with an overlay."
  (let ((by-start (make-hash-table))
        matches)
    (dolist (record records)
      (when-let* ((start (overlay-start (typst-overlay-record-overlay record))))
        (puthash start record by-start)))
    (dolist (element elements)
      (let* ((start (typst-overlay-element-beg element))
             (record (gethash start by-start)))
        (if (and record (typst-overlay--record-current-p record element))
            (remhash start by-start)
          (setq record nil))
        (push record matches)))
    (cons (nreverse matches) (hash-table-values by-start))))

(defun typst-overlay--record-current-p (record element)
  "Return non-nil if RECORD, whose overlay starts at ELEMENT, is ELEMENT's.
Its image, its error, or the result it is waiting for, then still
stands.  An equation whose compile could not be started is tried again
at every refresh."
  (and (= (overlay-end (typst-overlay-record-overlay record))
          (typst-overlay-element-end element))
       (equal (typst-overlay-element-cache-key (typst-overlay-record-element record))
              (typst-overlay-element-cache-key element))
       (not (eq (typst-overlay-record-state record) 'unstarted))))

(defun typst-overlay--unfinished-p (record unfinished)
  "Return non-nil if RECORD's overlay starts in one of the regions UNFINISHED."
  (let ((start (overlay-start (typst-overlay-record-overlay record))))
    (seq-some (lambda (region) (<= (car region) start (cdr region))) unfinished)))

(defun typst-overlay--keep-known (elements records unfinished)
  "Return ELEMENTS with the known equations of RECORDS among them, in order.
An equation without its closing $ yet takes the opening $ of the next
one, so the text between the equations after it reads as math, and
they do not.  Other unfinished text hides equations altogether.

So in the regions UNFINISHED, an equation stays an element if it was
found while the text around it was finished, and was not edited since.
Elements that overlap it are misread, and left out."
  (let (known result)
    (dolist (record records)
      (when (and (typst-overlay-record-known record)
                 (typst-overlay--text-unchanged-p record)
                 (typst-overlay--unfinished-p record unfinished))
        (let ((element (typst-overlay-record-element record))
              (overlay (typst-overlay-record-overlay record)))
          (setf (typst-overlay-element-beg element) (overlay-start overlay)
                (typst-overlay-element-end element) (overlay-end overlay))
          (push element known))))
    (setq known (nreverse known))
    (while (or elements known)
      (let ((new (car elements))
            (old (car known)))
        (cond
         ((or (null old)
              (and new (<= (typst-overlay-element-end new)
                           (typst-overlay-element-beg old))))
          (push (pop elements) result))
         ((or (null new)
              (<= (typst-overlay-element-end old)
                  (typst-overlay-element-beg new)))
          (push (pop known) result))
         ;; The same equation, though its prelude may have changed.
         ((and (= (typst-overlay-element-beg new) (typst-overlay-element-beg old))
               (= (typst-overlay-element-end new) (typst-overlay-element-end old)))
          (pop known)
          (push (pop elements) result))
         (t (pop elements)))))
    (nreverse result)))

(defun typst-overlay--reconcile (elements artifact-cache &optional unfinished)
  "Give each of ELEMENTS a record, and delete the records of others.
Elements without one yet are shown from ARTIFACT-CACHE, or else
compiled.  The disk is only checked for those: after an edit, every
equation after it has moved, and checking it for each of them is slow.

In the regions UNFINISHED, equations shown before are kept, see
`typst-overlay--keep-known'."
  (when unfinished
    (setq elements (typst-overlay--keep-known elements typst-overlay--records
                                              unfinished)))
  (pcase-let ((`(,matches . ,unmatched)
               (typst-overlay--match-records elements typst-overlay--records)))
    (dolist (record unmatched)
      (delete-overlay (typst-overlay-record-overlay record)))
    (setq typst-overlay--records
          (cl-mapcar (lambda (element record)
                       (or record (typst-overlay--make-record element)))
                     elements matches))
    (dolist (record typst-overlay--records)
      (unless (typst-overlay--unfinished-p record unfinished)
        (setf (typst-overlay-record-known record) t)))
    (let (compile)
      (dolist (record typst-overlay--records)
        ;; Only new ones are, see `typst-overlay--record-current-p'.
        (when (eq (typst-overlay-record-state record) 'unstarted)
          (let ((artifact (gethash (typst-overlay-element-cache-key
                                    (typst-overlay-record-element record))
                                   artifact-cache)))
            (if (typst-overlay--artifact-live-p artifact)
                (typst-overlay--show-image record artifact)
              (push record compile)))))
      (typst-overlay--start-renders (nreverse compile) artifact-cache))))

;; render
(defun typst-overlay--make-record (element)
  "Return a new, `unstarted' record for ELEMENT, with an overlay over it.
The overlay shows nothing yet.  It follows edits made while ELEMENT is
compiled, so the result is placed where ELEMENT is by then.  Text
typed right before or after ELEMENT stays outside it."
  (let ((overlay (make-overlay (typst-overlay-element-beg element)
                               (typst-overlay-element-end element)
                               nil t nil)))
    (overlay-put overlay 'typst-overlay-record t)
    (overlay-put overlay 'evaporate t)
    (make-typst-overlay-record :element element
                               :state 'unstarted
                               :overlay overlay)))

(defun typst-overlay--overlay-at-point ()
  "Return the Typst overlay at point, or nil."
  (seq-find
   (lambda (ov)
     (overlay-get ov 'typst-overlay))
   (overlays-at (point))))

(defun typst-overlay--hide-overlay (overlay)
  "Hide OVERLAY by clearing its display property.
Its face goes too, so the source keeps its own."
  (when (overlayp overlay)
    (overlay-put overlay 'display nil)
    (overlay-put overlay 'face nil)))

(defun typst-overlay--show-overlay (overlay)
  "Show OVERLAY again using its cached image."
  (when (overlayp overlay)
    (let ((image (overlay-get overlay 'typst-overlay-image)))
      (when image
        (overlay-put overlay 'display image)
        (overlay-put overlay 'face 'typst-overlay-equation)))))

(defun typst-overlay--eldoc (callback &rest _)
  "Document the error of the failed equation at point with CALLBACK.
For `eldoc-documentation-functions'.  Nothing is documented where
Flymake already shows a diagnostic, which Flymake documents itself."
  (unless (and (bound-and-true-p flymake-mode)
               (flymake-diagnostics (point)))
    (when-let* ((overlay (seq-find (lambda (ov) (overlay-get ov 'typst-overlay-error))
                                   (overlays-at (point)))))
      (funcall callback (overlay-get overlay 'typst-overlay-error)
               :thing "Typst" :face 'error))))

(defun typst-overlay--post-command-update ()
  "Hide overlay under point and restore the previously active one."
  (typst-overlay--handle-upward-entry)
  (let ((current (typst-overlay--overlay-at-point))
        (active typst-overlay--active-overlay))
    (unless (eq current active)
      (when (overlayp active)
        (typst-overlay--show-overlay active))
      (when (overlayp current)
        (typst-overlay--hide-overlay current))
      (setq typst-overlay--active-overlay current)))
  (typst-overlay--update-preview))

(defvar-local typst-overlay--preview nil
  "Overlay showing the image of the equation point is in, or nil.
See `typst-overlay-preview'.")

(defun typst-overlay--update-preview ()
  "Show the image of the equation being edited after it.
That is the equation of the hidden overlay at point.  While it is
being edited it has no overlay, until it is rendered again, so the
preview keeps its last image as long as point stays inside it.
Otherwise the preview is removed."
  (let ((active typst-overlay--active-overlay)
        (preview typst-overlay--preview))
    (cond
     ((and typst-overlay-preview (overlayp active) (overlay-buffer active))
      (unless (overlayp preview)
        ;; Like the equation overlays: text typed right before or
        ;; after the equation stays outside it.
        (setq preview (make-overlay (overlay-start active) (overlay-end active)
                                    nil t nil)
              typst-overlay--preview preview)
        (overlay-put preview 'evaporate t))
      ;; An overlay's image and text never change, so there is nothing
      ;; to update while it stays the active one.
      (unless (eq (overlay-get preview 'typst-overlay-source) active)
        (overlay-put preview 'typst-overlay-source active)
        (move-overlay preview (overlay-start active) (overlay-end active))
        (overlay-put preview 'after-string
                     (concat
                      ;; Below an equation that spans lines, else beside it.
                      (if (string-search "\n" (buffer-substring-no-properties
                                               (overlay-start active)
                                               (overlay-end active)))
                          "\n"
                        " ")
                      (propertize " "
                                  'display (append (overlay-get active 'typst-overlay-image)
                                                   ;; Room between it and the box.
                                                   '(:margin (4 . 2)))
                                  'face 'typst-overlay-preview)))))
     ((and (overlayp preview)
           (overlay-buffer preview)
           (<= (overlay-start preview) (point))
           (< (point) (overlay-end preview))))
     (t (typst-overlay--delete-preview)))))

(defun typst-overlay--delete-preview ()
  "Remove the preview, if any."
  (when (overlayp typst-overlay--preview)
    (delete-overlay typst-overlay--preview))
  (setq typst-overlay--preview nil))

(defun typst-overlay--invalidate-overlay (overlay &rest _args)
  "Delete OVERLAY if its underlying text is modified.
The next refresh then gives its equation a new record."
  (when (overlayp overlay)
    (when (eq overlay typst-overlay--active-overlay)
      (setq typst-overlay--active-overlay nil))
    (delete-overlay overlay)))

(defun typst-overlay--read-svg (svg-path)
  "Read SVG-PATH, drawing its black in the color of the text around it.
Emacs paints `currentColor' in the foreground of the text an image is
shown in, so equations follow theme changes without being reread."
  ;; As raw bytes, which is all an image needs, and much faster than
  ;; decoding the file as text.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally svg-path)
    (while (search-forward "#000000" nil t)
      (replace-match "currentColor" t t))
    (buffer-string)))

(defconst typst-overlay--typst-font-size 11.0
  "Typst's default text size in points, which equations are compiled at.")

(defconst typst-overlay--page-margin 1.0
  "Margin around each equation's image, in points.
As set in `typst-overlay--source-header'.")

(defun typst-overlay--create-image (svg-data)
  "Return an image of SVG-DATA sized relative to the surrounding text.
Its height is given in ems, so it follows the font where it is shown,
including `text-scale-adjust'.  SVG-DATA without a height in points
falls back to a fixed `typst-overlay-scale'.  It is aligned as
`typst-overlay--image-ascent' says."
  (if (string-match "<svg[^>]* height=\"\\([0-9.]+\\)pt\"" svg-data)
      (let ((height (string-to-number (match-string 1 svg-data))))
        (create-image svg-data 'svg t
                      :ascent (typst-overlay--image-ascent svg-data height)
                      :height (cons (* typst-overlay-scale
                                       (/ height typst-overlay--typst-font-size))
                                    'em)))
    (create-image svg-data 'svg t :ascent 'center :scale typst-overlay-scale)))

(defun typst-overlay--image-ascent (svg-data height)
  "Return the `:ascent' of an image of SVG-DATA, HEIGHT points high.
An inline equation sits on the baseline of the text around it: its
SVG says how far it reaches below the baseline, so the percentage of
the image above it is known.  Other images, such as display equations
or those cached before this was written to the SVG, are centered."
  (if (and (> height 0)
           (string-match "href=\"typst-overlay-depth:\\([-0-9.e]+\\)\"" svg-data))
      (let ((depth (+ (string-to-number (match-string 1 svg-data))
                      typst-overlay--page-margin)))
        (max 0 (min 100 (round (* 100 (/ (- height depth) height))))))
    'center))

(declare-function image-size "image.c" (spec &optional pixels frame))

(defun typst-overlay--too-large-p (image)
  "Return non-nil if Emacs does not draw IMAGE as it is too large.
See `max-image-size'.  Emacs draws an empty box of 30 by 30 pixels
instead.  Only tall images are checked, as it takes drawing them."
  (let ((height (car-safe (plist-get (cdr image) :height))))
    (and (numberp height)
         (> height 100)
         (display-graphic-p)
         (equal (image-size image t) '(30 . 30)))))

(defun typst-overlay--show-image (record artifact)
  "Show ARTIFACT, RECORD's image, on its overlay.
A table too large for Emacs to draw is given up instead."
  (let* ((svg-path (typst-overlay-artifact-svg-path artifact))
         (image (typst-overlay--create-image (typst-overlay--read-svg svg-path))))
    (typst-overlay--mark-used svg-path)
    (if (and (typst-overlay-element-table (typst-overlay-record-element record))
             (typst-overlay--too-large-p image))
        (typst-overlay--give-up-table record)
      (typst-overlay--put-image record image))))

(defun typst-overlay--give-up-table (record)
  "Show the source of RECORD's table, as it cannot be drawn.
The next refresh, which has to follow, renders what is in it."
  (puthash (typst-overlay-element-cache-key (typst-overlay-record-element record))
           t typst-overlay--undrawable)
  (setf (typst-overlay-record-state record) 'failed)
  (delete-overlay (typst-overlay-record-overlay record)))

(defun typst-overlay--put-image (record image)
  "Show IMAGE on RECORD's overlay."
  (let ((overlay (typst-overlay-record-overlay record)))
    (setf (typst-overlay-record-state record) 'visible)
    (overlay-put overlay 'display image)
    (overlay-put overlay 'face 'typst-overlay-equation)
    (overlay-put overlay 'typst-overlay t)
    (overlay-put overlay 'typst-overlay-image image)
    (overlay-put overlay 'modification-hooks '(typst-overlay--invalidate-overlay))
    (when (and (<= (overlay-start overlay) (point))
               (< (point) (overlay-end overlay)))
      (typst-overlay--hide-overlay overlay)
      (setq typst-overlay--active-overlay overlay)
      (typst-overlay--update-preview))))

;; Watched rather than given a Customize setter, so `setq' resizes
;; the equations too.
(defvar typst-overlay--resize-timer nil
  "Timer of the pending `typst-overlay--resize-images', or nil.")

(defun typst-overlay--scale-changed (&rest _)
  "Resize the equations shown, after `typst-overlay-scale' changes.
Watchers run before the new value is set, so this waits for it.  One
resize covers any changes made until then."
  (unless typst-overlay--resize-timer
    (setq typst-overlay--resize-timer
          (run-at-time 0 nil #'typst-overlay--resize-images))))

(add-variable-watcher 'typst-overlay-scale #'typst-overlay--scale-changed)

(defun typst-overlay--resize-images ()
  "Create the images of every buffer's equations again at their scale.
Each image keeps its SVG data, so nothing is read or compiled."
  (setq typst-overlay--resize-timer nil)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when typst-overlay-mode
        ;; The whole buffer, even when narrowed.
        (dolist (overlay (save-restriction
                           (widen)
                           (overlays-in (point-min) (point-max))))
          (when-let* ((image (overlay-get overlay 'typst-overlay-image)))
            (let ((resized (typst-overlay--create-image (plist-get (cdr image) :data))))
              (overlay-put overlay 'typst-overlay-image resized)
              ;; Hidden while point is in it.
              (when (overlay-get overlay 'display)
                (overlay-put overlay 'display resized)))))
        (when typst-overlay--preview
          (typst-overlay--delete-preview)
          (typst-overlay--update-preview))))))

(defun typst-overlay--teardown ()
  "Remove overlays and clear buffer-local runtime state."
  (setq typst-overlay--compile-queue nil
        typst-overlay--active-compiles 0)
  (cl-incf typst-overlay--session)
  (when (overlayp typst-overlay--active-overlay)
    (typst-overlay--show-overlay typst-overlay--active-overlay))
  (setq typst-overlay--active-overlay nil)
  (typst-overlay--delete-preview)
  (dolist (record typst-overlay--records)
    (delete-overlay (typst-overlay-record-overlay record)))
  (setq typst-overlay--records nil
        typst-overlay--artifact-cache nil))

;; batch compile
;;
;; Starting `typst' takes a few milliseconds, or most of a second if
;; it looks through the system's fonts (see
;; `typst-overlay-system-fonts'), and compiling an equation takes less
;; than a millisecond.  So the equations to render are compiled
;; in batches: one Typst document per batch, one page per equation,
;; written to one SVG per page.  Each equation sits in its own #[...]
;; block, so its prelude does not leak into the others.
;;
;; When a batch fails, `typst' reports only its first error and
;; writes no pages.  The error's line tells which equation failed, or
;; which prelude, shared by every equation that uses it.  Those are
;; marked failed and the rest is compiled again.  An error that cannot
;; be traced falls back to compiling each equation on its own.
;;
;; An error on a line of an equation's prelude does not tell the two
;; apart: typst reports a bad call of a function, as in $#f("a")$,
;; in the body of the function.  So each prelude is first evaluated on
;; its own, in a check before the first equation that uses it.  An
;; error in the check is the prelude's; one in an equation's block,
;; even on a line of its prelude, is that equation's.

(defconst typst-overlay--source-header
  (concat "#set page(width: auto, height: auto, margin: 1pt, fill: none)\n"
          "#set text(top-edge: \"bounds\", bottom-edge: \"bounds\")\n"
          "#set text(fill: rgb(\"#000000\"))\n"
          ;; How far an inline equation reaches below the baseline,
          ;; written to the SVG as a link on an empty box, which is
          ;; not drawn.  See `typst-overlay--image-ascent'.
          "#let typst-overlay-depth(body) = context {\n"
          "  if body.func() == math.equation and not body.block {\n"
          "    let depth = (measure(body).height\n"
          "      - measure(text(bottom-edge: \"baseline\", body)).height)\n"
          "    place(link(\"typst-overlay-depth:\" + str(depth.pt()), box()))\n"
          "  }\n"
          "}\n"
          ;; Emacs draws black in the color of the text in the buffer.
          ;; That suits text and lines, but not fills, as white text on
          ;; black would be white on white in a dark theme.  Almost
          ;; black, #010101, stays as it is.  As rgb, as Emacs draws
          ;; colors in other spaces, such as oklab, black.
          "#let typst-overlay-fill(fill) = {\n"
          "  if type(fill) != color { fill }\n"
          "  else if rgb(fill) == rgb(\"#000000\") { rgb(\"#010101\") }\n"
          "  else { rgb(fill) }\n"
          "}\n"
          "#let typst-overlay-fill-cell(it) = {\n"
          "  let args = it.fields()\n"
          "  let _ = args.remove(\"label\", default: none)\n"
          "  if it.func() == table.cell and \"fill\" in args {\n"
          "    let body = args.remove(\"body\")\n"
          "    table.cell(..args, fill: typst-overlay-fill(args.fill), body)\n"
          "  } else if it.func() in (table.header, table.footer) {\n"
          "    let children = args.remove(\"children\")\n"
          "    (it.func())(..args, ..children.map(typst-overlay-fill-cell))\n"
          "  } else { it }\n"
          "}\n"
          ;; There is no page to fill, so columns and rows that take a
          ;; part of it, as in 1fr and 50%, fit their content instead.
          ;; The table is laid out as if on an A4 page, whose text is 16
          ;; cm wide, and cut to its own width.  Its label tells that
          ;; its arguments were changed.
          "#let typst-overlay-table(it) = {\n"
          "  if it.at(\"label\", default: none) == <typst-overlay-table> {\n"
          "    layout(size => if size.width <= 16cm { it } else {\n"
          "      let width = if sys.version < version(0, 12, 0) { measure(it).width }\n"
          "        else { measure(width: 16cm, it).width }\n"
          "      box(width: calc.min(16cm, width), block(width: 16cm, it))\n"
          "    })\n"
          "  } else {\n"
          "    let (children, ..args) = it.fields()\n"
          "    let _ = args.remove(\"label\", default: none)\n"
          ;; A length such as 2cm is given as 0% + 2cm.
          "    let fit(size) = if type(size) in (fraction, ratio) { auto }\n"
          "      else if type(size) == relative and size.ratio != 0% { auto }\n"
          "      else { size }\n"
          "    for name in (\"columns\", \"rows\", \"column-gutter\", \"row-gutter\") {\n"
          "      let sizes = args.at(name, default: none)\n"
          "      if type(sizes) == array { args.insert(name, sizes.map(fit)) }\n"
          "    }\n"
          "    let fill = args.at(\"fill\", default: none)\n"
          "    args.fill = if type(fill) == function { (x, y) => typst-overlay-fill(fill(x, y)) }\n"
          "      else if type(fill) == array { fill.map(typst-overlay-fill) }\n"
          "      else { typst-overlay-fill(fill) }\n"
          "    [#table(..args, ..children.map(typst-overlay-fill-cell)) <typst-overlay-table>]\n"
          "  }\n"
          "}\n"
          ;; Likewise, text on a light fill is almost black.
          "#let typst-overlay-cell(it) = {\n"
          "  if type(it.fill) == color {\n"
          "    let (lightness, .., alpha) = oklab(it.fill).components()\n"
          "    if lightness > 65% and alpha > 50% { set text(fill: luma(1)); it } else { it }\n"
          "  } else { it }\n"
          "}\n"
          ;; What they refer to is elsewhere in the document, so they
          ;; are drawn as written, or a link as its text.
          "#let typst-overlay-references(body) = {\n"
          "  show ref: it => [\\@#str(it.target)]\n"
          "  show cite: it => [\\@#str(it.key)]\n"
          "  show footnote.entry: it => block(width: 16cm, it)\n"
          "  show link: it => if type(it.dest) == label { it.body } else { it }\n"
          "  body\n"
          "}\n"
          ;; Here, so that no name in the document hides what they use.
          "#let typst-overlay-drawing(body) = pad(y: 4pt, body)\n"
          ;; Number each job as if compiled on its own.
          "#let typst-overlay-start = {\n"
          "  counter(math.equation).update(0)\n"
          "  counter(footnote).update(0)\n"
          "  for kind in (image, table, raw) { counter(figure.where(kind: kind)).update(0) }\n"
          "}\n")
  "Typst source that starts every batch.")

(cl-defstruct typst-overlay-job
  element      ;; typst-overlay-element to render
  svg-path     ;; where its SVG goes in the cache
  records)     ;; typst-overlay-record of each equation it renders

(cl-defstruct typst-overlay-job-lines
  beg          ;; first line of the job's block
  end          ;; last line of its block
  check)       ;; (BEG . END) lines of the prelude check before it, or nil

(defun typst-overlay--job-prelude (element &optional dir root)
  "Return the prelude ELEMENT is compiled with, ending in a newline.
That is `typst-overlay-extra-prelude' and then its own, or \"\" if
both are empty.

If DIR and ROOT are given, the relative paths the prelude imports
from DIR are made absolute in ROOT, see `typst-overlay--root-paths'."
  (let ((prelude (concat
                  (unless (string-empty-p typst-overlay-extra-prelude)
                    (concat typst-overlay-extra-prelude "\n"))
                  (let ((text (typst-overlay-element-prelude-text element)))
                    (unless (string-empty-p text)
                      (concat text "\n"))))))
    (if (and dir root)
        (typst-overlay--root-paths prelude dir root)
      prelude)))

(defun typst-overlay--job-block (element prelude &optional dir root)
  "Return a Typst block rendering ELEMENT with PRELUDE.
PRELUDE is from `typst-overlay--job-prelude'.  The block ends in a
newline.  If DIR and ROOT are given, the relative paths of images in
ELEMENT are made absolute, see `typst-overlay--root-paths'.

Equations are measured by their ink, but a drawing lays out its labels
by Typst's default text edges, as in the document.  Typst lets inline
equations reach beyond those, by up to 0.455em, so a drawing gets room
above and below for labels at its edge, or they would be cut off."
  (let* ((text (typst-overlay-element-text element))
         (drawing (not (string-prefix-p "$" text)))
         (text (if (and drawing dir root)
                   (typst-overlay--root-paths text dir root)
                 text)))
    (concat
     "#[\n"
     (and drawing
          (concat
           "#set text(top-edge: \"cap-height\", bottom-edge: \"baseline\")\n"
           "#show table: typst-overlay-table\n"
           "#show table.cell: typst-overlay-cell\n"
           "#show: typst-overlay-references\n"))
     prelude
     "#typst-overlay-start\n"
     ;; On the same lines as the equation, so line
     ;; numbers in its errors still point at it.
     "#let typst-overlay-math = ["
     ;; An argument, as in #figure(diagram(...)), is written without a #.
     (and drawing (not (string-prefix-p "#" text)) "#")
     text "]\n"
     (if drawing
         "#typst-overlay-drawing(typst-overlay-math)\n"
       (concat "#typst-overlay-math\n"
               "#typst-overlay-depth(typst-overlay-math)\n"))
     "]\n")))

(defun typst-overlay--prelude-check (prelude)
  "Return Typst code that evaluates PRELUDE and draws nothing.
An error in it is PRELUDE's own, such as a file it imports that is
missing, and not that of an equation using it.  Ends in a newline."
  (concat "#let typst-overlay-prelude = [\n" prelude "]\n"))

(defun typst-overlay--batch-source (jobs &optional dir root)
  "Return (SOURCE . LINES) for compiling JOBS as one document.
LINES has a `typst-overlay-job-lines' per job, in order, telling
which lines of SOURCE belong to it.  DIR and ROOT are passed on to
`typst-overlay--job-prelude'.

Before the first job with each prelude comes a check of that prelude,
see `typst-overlay--prelude-check'."
  (let ((parts (list typst-overlay--source-header))
        (line (1+ (cl-count ?\n typst-overlay--source-header)))
        checked lines)
    (dolist (job jobs)
      (unless (eq job (car jobs))
        (push "#pagebreak()\n" parts)
        (cl-incf line))
      (let* ((element (typst-overlay-job-element job))
             (prelude (typst-overlay--job-prelude element dir root))
             (prelude-hash (typst-overlay-element-prelude-hash element))
             (block (typst-overlay--job-block element prelude dir root))
             check)
        (unless (or (string-empty-p prelude) (member prelude-hash checked))
          (push prelude-hash checked)
          (let ((code (typst-overlay--prelude-check prelude)))
            (push code parts)
            (setq check (cons line (+ line (cl-count ?\n code) -1)))
            (cl-incf line (cl-count ?\n code))))
        (push block parts)
        (push (make-typst-overlay-job-lines
               :beg line
               :end (+ line (cl-count ?\n block) -1)
               :check check)
              lines)
        (cl-incf line (cl-count ?\n block))))
    (cons (apply #'concat (nreverse parts)) (nreverse lines))))

(defun typst-overlay--project-root (dir)
  "Return the root of the project DIR is in, or DIR outside a project.
Typst may only read files in the root, so equations can import files
above DIR in their project, as in #import \"../defs.typ\"."
  (let ((root (when-let* ((project (project-current nil dir)))
                (file-name-as-directory (expand-file-name (project-root project))))))
    (if (and root (string-prefix-p root dir))
        root
      dir)))

(defun typst-overlay--root-paths (prelude dir root)
  "Return PRELUDE, or other code, with paths from DIR made absolute in ROOT.
Typst reads the source from stdin as if it were a file in ROOT, so a
relative path in #import \"defs.typ\" would be looked up in ROOT, not
in DIR next to the buffer's file.  Written from ROOT, as in
#import \"/sub/defs.typ\", it is found wherever DIR is.  Paths of
#import, #include, image(...) and such are rewritten; package and
absolute paths are left alone, as are those outside ROOT, which typst
then reports."
  (if (string= dir root)
      prelude
    (with-temp-buffer
      (insert prelude)
      (goto-char (point-min))
      (while (re-search-forward typst-overlay--path-regexp nil t)
        (let* ((group (if (match-beginning 1) 1 2))
               (written (match-string group))
               (path (save-match-data (expand-file-name written dir))))
          (when (and (not (string-match-p "\\`[/@]" written))
                     (string-prefix-p root path))
            (replace-match (concat "/" (file-relative-name path root)) t t nil group))))
      (buffer-string))))

(defun typst-overlay--compile-errors (output)
  "Return (LINE . MESSAGE) for each error in typst OUTPUT, in order.
OUTPUT is in typst's short diagnostic format.  Only errors in the
compiled source itself, not in imported files, have a location."
  (let ((start 0) errors)
    (while (string-match "^<stdin>:\\([0-9]+\\):[0-9]+: error: \\(.*\\)$"
                         output start)
      (push (cons (string-to-number (match-string 1 output))
                  (match-string 2 output))
            errors)
      (setq start (match-end 0)))
    (nreverse errors)))

(defun typst-overlay--job-error (errors job-lines)
  "Return the message of the last of ERRORS within JOB-LINES, or nil.
A syntax error is reported from the outside in, starting with the
unclosed delimiters around it, so the last one is the actual cause."
  (cdr (car (last (seq-filter
                   (lambda (error)
                     (<= (typst-overlay-job-lines-beg job-lines)
                         (car error)
                         (typst-overlay-job-lines-end job-lines)))
                   errors)))))

(defun typst-overlay--failed-jobs (jobs lines line)
  "Return the JOBS that fail because of an error at LINE, or nil.
LINES are the jobs' `typst-overlay-job-lines'.  An error in the check
of a prelude fails every job with that prelude.  One in a job's block
fails that job only, even on a line of its prelude: the prelude passed
its check, so the error comes from how the job's equation uses it."
  (let ((checked (cl-position-if
                  (lambda (job-lines)
                    (when-let* ((check (typst-overlay-job-lines-check job-lines)))
                      (<= (car check) line (cdr check))))
                  lines)))
    (if checked
        (let ((prelude-hash (typst-overlay-element-prelude-hash
                             (typst-overlay-job-element (nth checked jobs)))))
          (seq-filter (lambda (job)
                        (equal (typst-overlay-element-prelude-hash
                                (typst-overlay-job-element job))
                               prelude-hash))
                      jobs))
      (when-let* ((index (cl-position-if
                          (lambda (job-lines)
                            (<= (typst-overlay-job-lines-beg job-lines)
                                line
                                (typst-overlay-job-lines-end job-lines)))
                          lines)))
        (list (nth index jobs))))))

(defun typst-overlay--batch-pages (dir)
  "Return an alist of page number to SVG file in DIR."
  (mapcar (lambda (file)
            (cons (string-to-number (file-name-base file)) file))
          (directory-files dir t "\\`[0-9]+\\.svg\\'")))

(defun typst-overlay--max-active-compiles ()
  "Return `typst-overlay-max-active-compiles', but at least 1.
With 0, nothing would ever be compiled."
  (max 1 typst-overlay-max-active-compiles))

(defun typst-overlay--drain-compile-queue ()
  "Start queued batches until the concurrency limit is reached."
  (while (and typst-overlay--compile-queue
              (< typst-overlay--active-compiles (typst-overlay--max-active-compiles)))
    (let ((thunk (pop typst-overlay--compile-queue)))
      (funcall thunk))))

(defun typst-overlay--start-renders (records artifact-cache)
  "Start async renders for the equations of RECORDS.
Those with the same cache key, such as an $x$ written many times,
share one job, whose image is shown for all of them.  Jobs are spread
evenly over at most `typst-overlay-max-active-compiles' batches,
which run in parallel.  ARTIFACT-CACHE receives the results."
  (when records
    (let* ((jobs (mapcar
                  (lambda (group)
                    (let ((element (typst-overlay-record-element (car group))))
                      (dolist (record group)
                        (setf (typst-overlay-record-state record) 'compiling))
                      (make-typst-overlay-job
                       :element element
                       :svg-path (typst-overlay--artifact-svg-path
                                  (typst-overlay-element-cache-key element))
                       :records group)))
                  (typst-overlay--group-by-cache-key records)))
           (size (ceiling (length jobs)
                          (float (typst-overlay--max-active-compiles)))))
      (dolist (batch (seq-split jobs size))
        (typst-overlay--queue-batch batch artifact-cache)))))

(defun typst-overlay--group-by-cache-key (records)
  "Return RECORDS grouped by their element's cache key, as a list of lists.
Groups are ordered by their first record, and keep RECORDS' order."
  (let ((groups (make-hash-table :test #'equal))
        keys)
    (dolist (record records)
      (let ((key (typst-overlay-element-cache-key
                  (typst-overlay-record-element record))))
        (unless (gethash key groups)
          (push key keys))
        (push record (gethash key groups))))
    (mapcar (lambda (key) (nreverse (gethash key groups)))
            (nreverse keys))))

(defun typst-overlay--queue-batch (jobs artifact-cache)
  "Compile JOBS as one batch, now or once a compile slot is free.
ARTIFACT-CACHE receives the results."
  (let* ((buffer (current-buffer))
         (session typst-overlay--session)
         (start (lambda ()
                  (cl-incf typst-overlay--active-compiles)
                  (typst-overlay--run-batch jobs artifact-cache buffer session))))
    (if (< typst-overlay--active-compiles (typst-overlay--max-active-compiles))
        (funcall start)
      (setq typst-overlay--compile-queue
            (nconc typst-overlay--compile-queue (list start))))))

(defun typst-overlay--run-batch (jobs artifact-cache buffer session)
  "Compile JOBS of BUFFER into a temporary folder in the cache.
ARTIFACT-CACHE receives the results.  SESSION is the
`typst-overlay--session' the batch belongs to.

If the folder cannot be made or typst cannot be started, as when it
is no longer on PATH, see `typst-overlay--batch-not-started'."
  (let* (;; #import paths are relative to the buffer's file, or for
         ;; buffers without one, its directory.
         (file-dir (with-current-buffer buffer
                     (typst-overlay--buffer-dir)))
         (root (typst-overlay--project-root file-dir))
         (source (typst-overlay--batch-source jobs file-dir root))
         (cache-dir (file-name-directory
                     (typst-overlay-job-svg-path (car jobs))))
         (dir nil)
         ;; Typst takes the folder it runs in as the root of a source
         ;; read from stdin.
         (default-directory root))
    (condition-case err
        (progn
          (setq dir (make-temp-file (expand-file-name "batch-" cache-dir) t))
          (typst-overlay--compile-async
           (car source) dir
           (lambda (ok output)
             (unwind-protect
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (typst-overlay--finish-batch
                      jobs (cdr source) dir ok output artifact-cache session)))
               (delete-directory dir t)))))
      (file-error
       (when dir
         (delete-directory dir t))
       (typst-overlay--batch-not-started
        jobs artifact-cache (error-message-string err))))))

(defun typst-overlay--batch-not-started (jobs artifact-cache message)
  "Handle JOBS, whose batch could not be started, with error MESSAGE.
Its compile slot is freed, and its equations are underlined with
MESSAGE, in state `unstarted': unlike equations typst failed to
compile, they are compiled again at every refresh, so they are
rendered once typst can start.  Trying costs nothing while it cannot.
ARTIFACT-CACHE is passed on."
  (cl-decf typst-overlay--active-compiles)
  (dolist (job jobs)
    (typst-overlay--finish-job job artifact-cache message 'unstarted))
  (typst-overlay--drain-compile-queue)
  (typst-overlay--flymake-report))

(defun typst-overlay--font-args ()
  "Return the arguments telling typst which fonts it may use.
See `typst-overlay-system-fonts' and `typst-overlay-font-paths'."
  (append (unless typst-overlay-system-fonts
            '("--ignore-system-fonts"))
          (mapcan (lambda (dir) (list "--font-path" (expand-file-name dir)))
                  typst-overlay-font-paths)))

(defun typst-overlay--compile-async (source dir callback)
  "Compile SOURCE asynchronously to one SVG per page in DIR.
Pages are written as 1.svg, 2.svg, and so on.  CALLBACK receives
whether the compile succeeded and typst's output.  Signal an error,
leaving nothing behind, if typst cannot be started."
  (let* ((buffer (generate-new-buffer " *typst-overlay-compile*" t))
         (proc (condition-case err
                   (make-process
                    :name "typst-overlay-compile"
                    :buffer buffer
                    :command `("typst" "compile" "--diagnostic-format" "short"
                               "--format" "svg" ,@(typst-overlay--font-args)
                               "-" ,(expand-file-name "{p}.svg" dir))
                    :connection-type 'pipe
                    :noquery t
                    :sentinel
                    (lambda (proc _event)
                      (when (memq (process-status proc) '(exit signal))
                        (unwind-protect
                            (funcall callback
                                     (= (process-exit-status proc) 0)
                                     (with-current-buffer (process-buffer proc)
                                       (buffer-string)))
                          (when (buffer-live-p (process-buffer proc))
                            (kill-buffer (process-buffer proc)))))))
                 (error (kill-buffer buffer)
                        (signal (car err) (cdr err))))))
    (process-send-string proc source)
    (process-send-eof proc)
    proc))

(defun typst-overlay--finish-batch (jobs lines dir ok output artifact-cache session)
  "Handle a finished batch of JOBS, with LINES from its source.
DIR holds its pages, OK and OUTPUT are the compile result.
ARTIFACT-CACHE receives the results.  Batches from before a teardown,
whose SESSION is outdated, are ignored."
  (when (= session typst-overlay--session)
    (cl-decf typst-overlay--active-compiles)
    (typst-overlay--warn-unknown-fonts output)
    (let* ((given-up (hash-table-count typst-overlay--undrawable))
           (pages (typst-overlay--batch-pages dir))
           (errors (and (not ok) (typst-overlay--compile-errors output)))
           (location (car errors))
           failed)
      (cond
       ;; Success: each page goes to its job's cache file.
       ((and ok (= (length pages) (length jobs)))
        (cl-loop for job in jobs
                 for page from 1
                 do (rename-file (alist-get page pages)
                                 (typst-overlay-job-svg-path job) t)
                    (typst-overlay--finish-job job artifact-cache nil)))
       ;; A traceable error: fail those jobs, compile the rest again.
       ((and location
             (setq failed (typst-overlay--failed-jobs
                           jobs lines (car location))))
        (dolist (job failed)
          (typst-overlay--finish-job
           job artifact-cache
           (or (typst-overlay--job-error
                errors (nth (cl-position job jobs) lines))
               (cdr location))))
        (let ((rest (seq-difference jobs failed #'eq)))
          (when rest
            (typst-overlay--queue-batch rest artifact-cache))))
       ;; Anything else: compile each equation on its own.
       ((cdr jobs)
        (dolist (job jobs)
          (typst-overlay--queue-batch (list job) artifact-cache)))
       (t
        (typst-overlay--finish-job
         (car jobs) artifact-cache
         (or (typst-overlay--job-error errors (car lines))
             (typst-overlay--compile-error-summary output)))))
      (typst-overlay--drain-compile-queue)
      (if (> (hash-table-count typst-overlay--undrawable) given-up)
          (typst-overlay-refresh)
        (typst-overlay--flymake-report)))))

(defvar typst-overlay--warned-fonts nil
  "Fonts already warned about by `typst-overlay--warn-unknown-fonts'.")

(defun typst-overlay--warn-unknown-fonts (output)
  "Warn about each font typst OUTPUT says it could not find.
Typst then draws the equation in its default font, which is easy to
miss, so the warning says how to let typst find the font.  Each font
is warned about once."
  (unless typst-overlay-system-fonts
    (let ((start 0))
      (while (string-match "warning: unknown font family: \\(.*\\)$" output start)
        (let ((font (match-string 1 output)))
          (setq start (match-end 0))
          (unless (member font typst-overlay--warned-fonts)
            (push font typst-overlay--warned-fonts)
            (display-warning
             'typst-overlay
             (format-message
              "Typst did not find font \"%s\".  Add its folder to `typst-overlay-font-paths', or set `typst-overlay-system-fonts' to t"
              font))))))))

(defun typst-overlay--finish-job (job artifact-cache error &optional state)
  "Show the result of JOB for each of its equations: its SVG, or ERROR.
ERROR is nil for a successful result, which ARTIFACT-CACHE receives.
STATE is the state of a failed equation's record, by default `failed'.

An equation edited while compiling gets no result, and a new record at
the next refresh."
  (let ((artifact (unless error
                    (make-typst-overlay-artifact
                     :cache-key (typst-overlay-element-cache-key
                                 (typst-overlay-job-element job))
                     :svg-path (typst-overlay-job-svg-path job)))))
    (when artifact
      (puthash (typst-overlay-artifact-cache-key artifact) artifact artifact-cache))
    ;; The buffer may be narrowed to a part without the equation.
    (save-restriction
      (widen)
      (dolist (record (typst-overlay-job-records job))
        (cond
         ((not (typst-overlay--text-unchanged-p record))
          (delete-overlay (typst-overlay-record-overlay record)))
         (artifact (typst-overlay--show-image record artifact))
         ((and (null state)
               (typst-overlay-element-table (typst-overlay-record-element record)))
          (typst-overlay--give-up-table record))
         (t (typst-overlay--show-error record error state)))))))

(defun typst-overlay--name-char-p (char)
  "Return non-nil if CHAR, which may be nil, can be in a Typst name."
  (and char (string-match-p "[[:alnum:]_-]" (char-to-string char))))

(defun typst-overlay--text-unchanged-p (record)
  "Return non-nil if RECORD's overlay is still over its equation's text.
It is not if the text was edited since, if a refresh deleted the
overlay because the equation is gone, or if the name of a drawing is
now part of a longer one, as when #d becomes #dot."
  (let* ((overlay (typst-overlay-record-overlay record))
         (beg (overlay-start overlay))
         (end (overlay-end overlay)))
    (and (overlay-buffer overlay)
         (not (or (and (typst-overlay--name-char-p (char-before end))
                       (typst-overlay--name-char-p (char-after end)))
                  (and (typst-overlay--name-char-p (char-after beg))
                       (typst-overlay--name-char-p (char-before beg)))))
         (string= (buffer-substring-no-properties (overlay-start overlay)
                                                  (overlay-end overlay))
                  (typst-overlay-element-text
                   (typst-overlay-record-element record))))))

(defun typst-overlay--compile-error-summary (output)
  "Return the message of the first error in typst OUTPUT."
  (let ((lines (split-string output "\n" t "[ \t]+")))
    (or (seq-some (lambda (line)
                    (and (string-match "\\(?:\\`\\|: \\)error: \\(.*\\)" line)
                         (match-string 1 line)))
                  lines)
        (car lines)
        "Compilation failed")))

(defun typst-overlay--show-error (record message &optional state)
  "Mark RECORD's equation as failed with the error MESSAGE.
It is underlined with face `typst-overlay-error', and MESSAGE is shown
when point enters it.  The record's STATE is `failed', or `unstarted'
if its compile could not be started."
  (let ((overlay (typst-overlay-record-overlay record)))
    (setf (typst-overlay-record-state record) (or state 'failed))
    (overlay-put overlay 'face 'typst-overlay-error)
    (overlay-put overlay 'typst-overlay-error message)
    (overlay-put overlay 'help-echo message)
    (overlay-put overlay 'modification-hooks '(typst-overlay--invalidate-overlay))))

;; flymake
(defvar-local typst-overlay--flymake-report-fn nil
  "Report function from the latest Flymake check, or nil.")

(defun typst-overlay--error-overlays ()
  "Return the overlays of failed equations, in buffer order."
  (sort (seq-filter (lambda (ov) (overlay-get ov 'typst-overlay-error))
                    (overlays-in (point-min) (point-max)))
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun typst-overlay--flymake-report ()
  "Report the failed equations to Flymake, if it has asked for them.
Compiles finish after Flymake's check, so this is called again as
their results come in.  Each report replaces the previous one.

Nothing is reported while the backend is not one of the buffer's
`flymake-diagnostic-functions', as Flymake would still take it."
  (when (and typst-overlay--flymake-report-fn
             (bound-and-true-p flymake-mode)
             (memq #'typst-overlay-flymake flymake-diagnostic-functions))
    (save-restriction
      (widen)
      (funcall typst-overlay--flymake-report-fn
               (mapcar (lambda (overlay)
                         (flymake-make-diagnostic
                          (current-buffer)
                          (overlay-start overlay) (overlay-end overlay)
                          :error
                          (let ((message (overlay-get overlay 'typst-overlay-error)))
                            ;; Flymake 1.4 and later take an origin.
                            (if (fboundp 'flymake-diagnostic-origin)
                                (list "typst-overlay" nil message)
                              message))))
                       (typst-overlay--error-overlays))
               ;; Without a region, Flymake keeps the diagnostics of
               ;; earlier reports in the same check.
               :region (cons (point-min) (point-max))))))

(defun typst-overlay-flymake (report-fn &rest _args)
  "Flymake backend for equations that failed to compile.
`typst-overlay-mode' adds it to `flymake-diagnostic-functions' where
`typst-overlay-use-flymake' applies.  It
reports the errors of the last `typst-overlay-refresh' to REPORT-FN,
and keeps reporting as compiles finish."
  (setq typst-overlay--flymake-report-fn report-fn)
  (typst-overlay--flymake-report))

(defun typst-overlay--add-flymake-backend ()
  "Add `typst-overlay-flymake' to the buffer's Flymake backends.
Only where `typst-overlay-use-flymake' applies.  Eglot replaces the
backends with its own when it starts, and restores those it saved when
it stops, so this also runs from `eglot-managed-mode-hook'."
  (when (and (if (eq typst-overlay-use-flymake 'org)
                 (derived-mode-p 'org-mode)
               typst-overlay-use-flymake)
             (not (memq #'typst-overlay-flymake flymake-diagnostic-functions)))
    (add-hook 'flymake-diagnostic-functions #'typst-overlay-flymake nil t)
    (when (bound-and-true-p flymake-mode)
      (flymake-start))))

;; The backend runs no code from the buffer, it only reports errors
;; found by `typst-overlay-mode', so Flymake may run it in untrusted
;; buffers too.  See `trusted-content'.
(put 'typst-overlay-flymake 'flymake-always-safe t)

(defun typst-overlay--cache-dir ()
  "Return the directory for the current buffer's cached SVG files.
It is in `typst-overlay-cache-directory', named after the folder of
the buffer's file, or for buffers without one, such as org-capture's,
its own folder; see `typst-overlay--cache-dir-name'.

Each folder has its own, so equations whose preludes name files by
relative paths, which may differ between folders, cannot share
images."
  (expand-file-name (typst-overlay--cache-dir-name (typst-overlay--buffer-dir))
                    typst-overlay-cache-directory))

(defun typst-overlay--cache-dir-name (dir)
  "Return the name of the cache folder for the files in DIR.
Like backup files in `backup-directory-alist', it is DIR's path with
each / written as ! and each ! as !!, and a drive such as c: as
!drive_c, as : is not allowed in file names on Windows.  A name longer
than 100 characters is replaced by its hash, so the path stays well
within the length Windows allows."
  (let ((name (replace-regexp-in-string
               "/" "!"
               (replace-regexp-in-string
                "\\`\\([a-zA-Z]\\):" "!drive_\\1"
                (replace-regexp-in-string "!" "!!" dir)))))
    (if (> (length name) 100)
        (md5 name)
      name)))

(defun typst-overlay--artifact-svg-path (cache-key)
  "Return the cached SVG path for CACHE-KEY."
  (let ((cache-dir (typst-overlay--cache-dir)))
    (unless (file-directory-p cache-dir)
      (make-directory cache-dir t))
    (expand-file-name (concat cache-key ".svg") cache-dir)))

(defvar typst-overlay--used-images (make-hash-table :test #'equal)
  "Cached images marked as used this session, by path.")

(defun typst-overlay--mark-used (svg-path)
  "Mark the cached image SVG-PATH as used now, once a session.
Its modification time is set to now, so it is kept by
`typst-overlay--prune-cache'.  A cache that cannot be written to is
left as it is."
  (unless (gethash svg-path typst-overlay--used-images)
    (puthash svg-path t typst-overlay--used-images)
    (when (file-writable-p svg-path)
      (set-file-times svg-path))))

(defconst typst-overlay--cache-image-regexp "\\`[0-9a-f]\\{32\\}\\.svg\\'"
  "Regexp matching the name of a cached image, its cache key.")

(defconst typst-overlay--batch-folder-regexp "\\`batch-[a-zA-Z0-9]\\{6\\}\\'"
  "Regexp matching the name of a folder made by `typst-overlay--run-batch'.")

(defvar typst-overlay--last-prune nil
  "When the cache was last pruned, or nil if not yet this session.")

(defun typst-overlay--schedule-prune ()
  "Prune the cache once Emacs is idle, if not done in the last day."
  (when (and typst-overlay-cache-max-age
             (or (null typst-overlay--last-prune)
                 (> (float-time (time-since typst-overlay--last-prune)) 86400)))
    (setq typst-overlay--last-prune (current-time))
    (run-with-idle-timer 5 nil #'typst-overlay--prune-cache)))

(defun typst-overlay--prune-cache ()
  "Delete the cached images not used in `typst-overlay-cache-max-age' days.
See `typst-overlay--sweep-cache' for what else is deleted."
  (when typst-overlay-cache-max-age
    (typst-overlay--sweep-cache
     (time-subtract nil (days-to-time typst-overlay-cache-max-age)))))

(defun typst-overlay--cache-folders ()
  "Return the folders of images in the cache that can be written to."
  (when (file-directory-p typst-overlay-cache-directory)
    (seq-filter (lambda (folder)
                  (and (file-directory-p folder) (file-writable-p folder)))
                (directory-files typst-overlay-cache-directory t
                                 "\\`\\(?:!\\|[0-9a-f]\\{32\\}\\'\\)"))))

(defun typst-overlay--sweep-cache (&optional limit)
  "Delete the cached images last used before the time LIMIT, or all if nil.
Compile folders last changed more than a day ago are deleted too, as
Emacs must have exited before typst finished, and then cache folders
left empty.  Only files and folders named as the cache names them are
touched, so nothing else in `typst-overlay-cache-directory' is
deleted, whatever it is set to.
Folders that cannot be written to are left as they are."
  (let ((batch-limit (time-subtract nil (days-to-time 1))))
    (dolist (folder (typst-overlay--cache-folders))
      (dolist (file (directory-files folder t typst-overlay--cache-image-regexp))
        (when (or (null limit)
                  (time-less-p (file-attribute-modification-time (file-attributes file))
                               limit))
          (delete-file file)))
      (dolist (dir (directory-files folder t typst-overlay--batch-folder-regexp))
        (let ((attributes (file-attributes dir)))
          ;; A folder itself, not a file or a link to one.
          (when (and (eq (file-attribute-type attributes) t)
                     (file-writable-p dir)
                     (time-less-p (file-attribute-modification-time attributes)
                                  batch-limit))
            (delete-directory dir t))))
      (when (and (directory-empty-p folder)
                 (file-writable-p typst-overlay-cache-directory))
        (delete-directory folder)))))

;;;###autoload
(defun typst-overlay-clear-cache ()
  "Delete all cached images, of every file, after asking.
Equations already shown stay as they are, and others are compiled
again when they are next needed.  To compile the current buffer's
equations again, use \\[universal-argument] \\[typst-overlay-refresh] instead.

Only what typst-overlay made in `typst-overlay-cache-directory' is
deleted."
  (interactive)
  (let ((images (mapcan (lambda (folder)
                          (directory-files folder t typst-overlay--cache-image-regexp))
                        (typst-overlay--cache-folders)))
        (directory (abbreviate-file-name typst-overlay-cache-directory))
        (bytes 0))
    (dolist (image images)
      ;; Another Emacs may have deleted it since.
      (cl-incf bytes (or (file-attribute-size (file-attributes image)) 0)))
    (cond
     ((null images)
      (message "No cached images in %s" directory))
     ((y-or-n-p (format "Delete %d cached image%s (%s) in %s? "
                        (length images)
                        (if (cdr images) "s" "")
                        (file-size-human-readable bytes)
                        directory))
      (typst-overlay--sweep-cache)
      (message "Deleted the cached images in %s" directory)))))

;; loop
(defun typst-overlay-refresh (&optional force)
  "Refresh Typst overlays for the current buffer.
Only equations that changed are compiled again.

With a prefix argument FORCE, every equation is compiled again,
without the images cached for it, and the version of typst is read
again.  This retries equations that failed for a reason outside the
buffer, such as a package that could not be downloaded, and redraws
those that depend on something the cache does not track, such as a
font installed since, or typst upgraded while Emacs runs.  Their
source is shown until they are compiled."
  (interactive "P")
  (unless typst-overlay-mode
    (user-error "Mode typst-overlay-mode not active"))
  (when force
    (setq typst-overlay--typst-version-line nil)
    (typst-overlay--teardown)
    (clrhash typst-overlay--undrawable)
    ;; Empty, rather than read from the cache folder, so that no image
    ;; is reused.
    (setq typst-overlay--artifact-cache (typst-overlay--make-artifact-cache)))
  (typst-overlay--ensure-runtime)
  ;; The whole buffer, even when narrowed, or every equation outside
  ;; the narrowing would lose its overlay.
  (let ((given-up (hash-table-count typst-overlay--undrawable)))
    (save-restriction
      (widen)
      (let ((analysis (funcall typst-overlay--analyzer)))
        (typst-overlay--reconcile
         (typst-overlay--snapshot analysis)
         typst-overlay--artifact-cache
         (typst-overlay-analysis-unfinished analysis))))
    ;; A table in the cache may be too large to draw.
    (when (> (hash-table-count typst-overlay--undrawable) given-up)
      (typst-overlay-refresh)))
  (typst-overlay--flymake-report)
  t)

;; mode
(defun typst-overlay-save-refresh ()
  "Refresh Typst overlays if `typst-overlay-mode' is active.
Intended for use in `after-save-hook'."
  (when typst-overlay-mode
    (typst-overlay-refresh)))

;; Emacs runs the change hooks only in the buffer an edit is made in,
;; but the edit changes the text of its base buffer and of every indirect
;; clone too.  So they share one timer, kept in the base buffer, which
;; refreshes all of them.
(defvar-local typst-overlay--idle-timer nil
  "Timer of the pending idle refresh, or nil.
Only set in base buffers, for every buffer that shares their text.")

(defun typst-overlay--base-buffer ()
  "Return the buffer whose text the current buffer shows, often itself."
  (or (buffer-base-buffer) (current-buffer)))

(defun typst-overlay--buffers-sharing-text (base)
  "Return the buffers with the text of BASE and `typst-overlay-mode' on."
  (seq-filter (lambda (buffer)
                (and (eq (or (buffer-base-buffer buffer) buffer) base)
                     (buffer-local-value 'typst-overlay-mode buffer)))
              (buffer-list)))

(defun typst-overlay--schedule-refresh (&rest _)
  "Refresh overlays once Emacs is idle, after an edit.
Waits `typst-overlay-idle-refresh-delay' seconds; for
`after-change-functions'.  An idle timer counts from the last input,
so one scheduled refresh covers the edits typed until then."
  (when-let* ((delay typst-overlay-idle-refresh-delay))
    (with-current-buffer (typst-overlay--base-buffer)
      (unless typst-overlay--idle-timer
        (setq typst-overlay--idle-timer
              (run-with-idle-timer delay nil #'typst-overlay--idle-refresh
                                   (current-buffer)))))))

(defun typst-overlay--idle-refresh (base)
  "Refresh the overlays of the buffers with the text of BASE.
For the idle timer of BASE."
  (when (buffer-live-p base)
    (with-current-buffer base
      (setq typst-overlay--idle-timer nil))
    (dolist (buffer (typst-overlay--buffers-sharing-text base))
      (with-current-buffer buffer
        (typst-overlay-refresh)))))

(defun typst-overlay--cancel-idle-refresh ()
  "Cancel the pending idle refresh, if any, unless another buffer needs it."
  (let ((base (typst-overlay--base-buffer)))
    (unless (typst-overlay--buffers-sharing-text base)
      (with-current-buffer base
        (when typst-overlay--idle-timer
          (cancel-timer typst-overlay--idle-timer)
          (setq typst-overlay--idle-timer nil))))))

(defvar-local typst-overlay--last-point nil
  "Tracks previous point location to detect upward cursor movement into overlays.")

(defconst typst-overlay--line-up-commands
  '(previous-line previous-logical-line evil-previous-line evil-previous-visual-line)
  "Commands that move point up by lines.
See `typst-overlay--handle-upward-entry'.")

(defun typst-overlay--handle-upward-entry ()
  "Jump to overlay end if moving up a line into a `typst-overlay'.
A shown image is a single glyph at the start of its equation, so
moving up onto it would put point on the first line of an equation
that spans lines.  Other commands, such as searching or clicking,
put point where they meant to."
  (let ((curr-point (point)))
    (when (and typst-overlay--last-point
               (memq this-command typst-overlay--line-up-commands)
               (< curr-point typst-overlay--last-point)) ; Moving upwards
      (when-let* ((typst-ov (typst-overlay--overlay-at-point)))
        (unless (and (>= typst-overlay--last-point (overlay-start typst-ov))
                     (<= typst-overlay--last-point (overlay-end typst-ov)))
          (goto-char (1- (overlay-end typst-ov))))))
    (setq typst-overlay--last-point curr-point)))

(defun typst-overlay--missing-requirement ()
  "Return a message describing a missing requirement, or nil."
  (cond
   ((not (image-type-available-p 'svg))
    "This Emacs cannot display SVG images; it must be built with SVG support (librsvg)")
   ((not (executable-find "typst"))
    "Binary typst not found in PATH")
   ((not (treesit-language-available-p 'typst))
    (format "Typst tree-sitter grammar not found; install it with `M-x treesit-install-language-grammar' from %s"
            typst-overlay--grammar-url))))

(defun typst-overlay--enable ()
  "Set up `typst-overlay-mode' in the current buffer."
  (when-let* ((problem (typst-overlay--missing-requirement)))
    ;; Leave the mode off rather than half set up.
    (setq typst-overlay-mode nil)
    (user-error "%s" problem))
  (setq-local typst-overlay--analyzer
              (if (derived-mode-p 'org-mode)
                  #'typst-overlay--analyze-org
                #'typst-overlay--analyze-typst))
  (typst-overlay--ensure-runtime)
  (typst-overlay--schedule-prune)
  (setq typst-overlay--last-point (point))
  (add-hook 'post-command-hook #'typst-overlay--post-command-update nil t)
  (add-hook 'after-change-functions #'typst-overlay--schedule-refresh nil t)
  (add-hook 'change-major-mode-hook #'typst-overlay--turn-off nil t)
  (add-hook 'clone-indirect-buffer-hook #'typst-overlay--set-up-clone nil t)
  (add-hook 'eglot-managed-mode-hook #'typst-overlay--add-flymake-backend nil t)
  (add-hook 'eldoc-documentation-functions #'typst-overlay--eldoc nil t)
  ;; Org buffers, for one, have no ElDoc function until now.
  (when global-eldoc-mode
    (turn-on-eldoc-mode))
  (typst-overlay-refresh)
  (typst-overlay--add-flymake-backend))

(defun typst-overlay--turn-off ()
  "Turn `typst-overlay-mode' off, for `change-major-mode-hook'.
A major mode starts by killing the buffer's local variables, which
would leave the overlays in the buffer with nothing keeping track of
them, shown again on top by the next `typst-overlay-mode'."
  (typst-overlay-mode -1))

(defun typst-overlay--set-up-clone ()
  "Give an indirect clone of a buffer its own overlays and state.
For `clone-indirect-buffer-hook', which runs in the clone.  A clone,
such as the buffer of `org-capture', starts with copies of the
overlays and with the very records of the buffer it was cloned from,
so a refresh in it would delete the overlays of the other.

Only the artifact cache stays shared: it maps cache keys to files,
whichever buffer rendered them, so an equation compiled in the clone
is not compiled again in the other buffer."
  (when typst-overlay-mode
    (save-restriction
      (widen)
      (dolist (overlay (overlays-in (point-min) (point-max)))
        (when (or (overlay-get overlay 'typst-overlay-record)
                  ;; The preview.
                  (overlay-get overlay 'typst-overlay-source))
          (delete-overlay overlay))))
    (setq typst-overlay--records nil
          typst-overlay--active-overlay nil
          typst-overlay--preview nil
          typst-overlay--compile-queue nil
          typst-overlay--active-compiles 0
          typst-overlay--flymake-report-fn nil)
    (typst-overlay-refresh)))

(defun typst-overlay--disable ()
  "Tear down `typst-overlay-mode' in the current buffer."
  (remove-hook 'post-command-hook #'typst-overlay--post-command-update t)
  (remove-hook 'after-change-functions #'typst-overlay--schedule-refresh t)
  (remove-hook 'change-major-mode-hook #'typst-overlay--turn-off t)
  (remove-hook 'clone-indirect-buffer-hook #'typst-overlay--set-up-clone t)
  (typst-overlay--cancel-idle-refresh)
  (kill-local-variable 'typst-overlay--last-point)
  (typst-overlay--teardown)
  ;; Clear the diagnostics of the overlays just deleted.
  (typst-overlay--flymake-report)
  (remove-hook 'flymake-diagnostic-functions #'typst-overlay-flymake t)
  (remove-hook 'eglot-managed-mode-hook #'typst-overlay--add-flymake-backend t)
  (remove-hook 'eldoc-documentation-functions #'typst-overlay--eldoc t)
  (kill-local-variable 'typst-overlay--flymake-report-fn))

;;;###autoload
(define-minor-mode typst-overlay-mode
  "Render Typst math overlays."
  :lighter " TypstOv"
  (if typst-overlay-mode
      (typst-overlay--enable)
    (typst-overlay--disable)))

(provide 'typst-overlay)

;;; typst-overlay.el ends here
