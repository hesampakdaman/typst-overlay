;;; typst-overlay-test.el --- Tests for typst-overlay -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Table-driven tests.  Detection cases are (NAME INPUT EXPECTED),
;; where EXPECTED is the list of equation texts, in buffer order, that
;; should be detected in INPUT.  Edit cases cover what is compiled
;; again after the buffer changes, and what each equation then shows.
;;
;; Run with:
;;
;;   emacs --batch -Q -L . -l test/typst-overlay-test.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'flymake)
(require 'image)  ; before `create-image' is stubbed, so loading it later cannot undo that
(require 'org)
(require 'typst-overlay)

(defvar eglot-managed-mode-hook)

(defun typst-overlay-test--detect (setup input)
  "Insert INPUT, call SETUP, and return the detected equation texts.
Also check that each node's region contains exactly its text."
  (with-temp-buffer
    (insert input)
    (funcall setup)
    (let ((analysis (funcall typst-overlay--analyzer)))
      (mapcar (lambda (node)
                (let ((text (typst-overlay-render-node-text node)))
                  (should (equal (buffer-substring-no-properties
                                  (typst-overlay-render-node-beg node)
                                  (typst-overlay-render-node-end node))
                                 text))
                  text))
              (typst-overlay-analysis-render-nodes analysis)))))

(defun typst-overlay-test--run-cases (setup cases)
  "Check every case in CASES, preparing each buffer with SETUP.
The case name is part of the compared value so failures show it."
  (dolist (case cases)
    (pcase-let ((`(,name ,input ,expected) case))
      (should (equal (list name expected)
                     (list name (typst-overlay-test--detect setup input)))))))

(defun typst-overlay-test--setup-org ()
  "Prepare the current buffer for the org analyzer."
  (org-mode)
  (setq-local typst-overlay--analyzer #'typst-overlay--analyze-org))

(defun typst-overlay-test--setup-typst ()
  "Prepare the current buffer for the Typst analyzer."
  (treesit-parser-create 'typst)
  (setq-local typst-overlay--analyzer #'typst-overlay--analyze-typst))

;;; Org

(defconst typst-overlay-test--org-cases
  '(;; Detected
    ("inline" "The area is $pi r^2$ here." ("$pi r^2$"))
    ("adjacent" "$alpha$$beta$" ("$alpha$" "$beta$"))
    ("display on one line" "Sum: $ x + y $ done." ("$ x + y $"))
    ("display block" "$\n  x = 1\n$" ("$\n  x = 1\n$"))
    ("indented display block" "  $\n  x\n  $" ("$\n  x\n  $"))
    ("display closing on content line" "$\n  x = 1 $" ("$\n  x = 1 $"))
    ("inline wrapped across lines" "so $a +\nb$ holds" ("$a +\nb$"))
    ("escaped backslash before $" "a \\\\$x$ b" ("$x$"))
    ("after stray $ and blank line" "a $ b\n\nlater $z$" ("$z$"))
    ("after heading" "a $ b\n* Heading\nthen $y$" ("$y$"))
    ("nested math (#6)" "a $#table($x$)$ b" ("$#table($x$)$"))
    ("dollar in a string in code" "$#table(\"a $ b\")$ c" ("$#table(\"a $ b\")$"))
    ("escaped dollar inside math" "$a \\$ b$ c" ("$a \\$ b$"))
    ("half-open interval" "an $[0, 1)$ interval" ("$[0, 1)$"))
    ("variable in math" "$#x$ var" ("$#x$"))
    ("unclosed outer: found up to the next $" "$#table($x$ unclosed" ("$#table($"))
    ("syntax error: unclosed parenthesis" "a $frac(1, 2$ b" ("$frac(1, 2$"))
    ("trailing subscript swallows the closing $" "a $E_$ b $x$ c" ("$E_$" "$x$"))
    ;; Not detected
    ("escaped dollars before words" "use \\$a or \\$b" ())
    ("prices" "costs $5 and $10 total" ())
    ("empty span" "$$" ())
    ("lone dollar" "a $ b" ())
    ("inline code" "~$a$~ and =$b$=" ())
    ("src block" "#+begin_src sh\necho \"$a\" \"$b\"\n#+end_src" ())
    ("example block" "#+begin_example\n$ x $\n#+end_example" ())
    ("keyword line" "#+title: $x$" ()))
  "Org cases: (NAME INPUT EXPECTED).")

(ert-deftest typst-overlay-test-org-detection ()
  "The org analyzer detects exactly the expected equations."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--run-cases #'typst-overlay-test--setup-org
                                 typst-overlay-test--org-cases))

;;; Typst

(defconst typst-overlay-test--typst-cases
  '(;; Detected
    ("inline and display" "Text $x$ and $ y $." ("$x$" "$ y $"))
    ("inside content block" "#box[inside $c$]\nend $d$" ("$c$" "$d$"))
    ("after code" "#let v = 2\n#box[text]\n$u$" ("$u$"))
    ("before parse error" "Before $p$.\n#let broken = (\nAfter $q$." ("$p$"))
    ("nested math (#6)" "a $#table($x$)$ b" ("$#table($x$)$"))
    ("nested in content in math" "$ x #[where $y$] $ and $z$" ("$ x #[where $y$] $" "$z$"))
    ("content passed to a function" "#enum(enum.item[$x$])" ("$x$"))
    ("content bound by #let" "#let c = [$c$]" ("$c$"))
    ("arguments of a call" "#stack(spacing: 2pt, $x$, $y$)" ("$x$" "$y$"))
    ("arguments of a nested call"
     "#stack(spacing: 2pt, box($a$, [$b$]), $x$)" ("$a$" "$b$" "$x$"))
    ("display math as an argument" "#align(center, $ x $)" ("$ x $"))
    ("argument beside a caption" "#figure($ x $, caption: [A $y$])" ("$ x $" "$y$"))
    ("argument beside a call" "#grid(columns: 2, $x$, box($y$))" ("$x$" "$y$"))
    ("named argument" "#figure([a], caption: $y$)" ("$y$"))
    ;; Broken equations are kept and the rest continues
    ("broken equation among sections"
     "= Intro\n\nFirst $a$ and $b^2$.\n\n= Methods\n\nBroken $frac(1, 2$ here.\n\nThen $c$.\n\n= Results\n\n$ sum_(i=1)^n i $\n"
     ("$a$" "$b^2$" "$frac(1, 2$" "$c$" "$ sum_(i=1)^n i $"))
    ("unclosed string in math"
     "Good $a$.\n\nBroken $ \"oops $ here.\n\nAfter $b$ and $c$.\n"
     ("$a$" "$ \"oops $" "$b$" "$c$"))
    ("broken equation inside a content block"
     "#block[\n  Inside $a$ and $frac(1, 2$.\n]\n\nOutside $b$.\n"
     ("$a$" "$frac(1, 2$" "$b$"))
    ("two broken equations"
     "$a$ then $frac(1$ and $ \"x $ then $b$.\n"
     ("$a$" "$frac(1$" "$ \"x $" "$b$"))
    ("two broken equations under a heading"
     "= A\n\nOne $frac(1, 2$.\n\nGood $a$.\n\nTwo $ \"oops $.\n\nGood $b$.\n"
     ("$frac(1, 2$" "$a$" "$ \"oops $" "$b$"))
    ("dollars in raw text are not blamed"
     "= A\n\nRaw `$ \"x $` here.\n\nBroken $frac(1, 2$.\n\nAfter $b$.\n"
     ("$frac(1, 2$" "$b$"))
    ("clean math before a broken equation is skipped whole"
     "= A\n\n#let r = $b$\n#let n(x) = $x$\n\nBroken $frac(1, 2$.\n\nAfter $c$.\n"
     ("$frac(1, 2$" "$c$"))
    ("code still recognised after a broken equation"
     "Broken $frac(1, 2$.\n\n#let f = $a$\n\nAfter $b$.\n"
     ("$frac(1, 2$" "$b$"))
    ("dollars in a comment are not blamed"
     "= A\n\n// see $ \"x $ here\n\nBroken $frac(1, 2$.\n\nAfter $b$.\n"
     ("$frac(1, 2$" "$b$"))
    ("broken equation as an argument"
     "#stack($a$, $frac(1, 2$)\n\nText $b$ and $c$.\n"
     ("$a$" "$frac(1, 2$" "$b$" "$c$"))
    ;; The grammar takes the closing $ as the operand of a trailing
    ;; operator, and the math goes on to the next $.
    ("trailing subscript swallows the closing $"
     "Intro $a$.\n\nBroken $E_$ here.\n\nLater $b$ and $c^2$.\n"
     ("$a$" "$E_$" "$b$" "$c^2$"))
    ("trailing superscript, in the same paragraph"
     "A $E^$ b $x$ c $y$." ("$E^$" "$x$" "$y$"))
    ("trailing fraction" "A $x/$ b $x$ c." ("$x/$" "$x$"))
    ("dollars in a string or escaped in math are not swallowed"
     "A $\"cost $5\"$ b $x \\$ y$ c $z$." ("$\"cost $5\"$" "$x \\$ y$" "$z$"))
    ;; Not detected
    ("bound in #let" "#let f = $a$" ())
    ("nested in math in code" "#let f = $x #[where $y$]$" ())
    ("inside code expression" "#box[#let k = 1 and $z$]" ())
    ("after parse error" "#let h = (\n$e$" ())
    ("in a function" "#enum(numbering: n => [$d_#n$])" ())
    ("in a function defined with #let" "#let f(x) = [$x^2$]" ())
    ("in a function's code block" "#let f(y) = { [$y$] }" ())
    ("in a show rule's function" "#show heading: it => [$h$ #it]" ())
    ("in a for loop" "#for i in range(3) [$i$]" ())
    ("in a while loop" "#while false [$w$]" ())
    ("argument in a function defined with #let" "#let f(x) = table($x$)" ())
    ("in a code block" "#{ let a = 1; $a$ }" ())
    ("argument in a code block" "#{ let a = 1; box($a$) }" ())
    ("argument in a for loop" "#for i in (1, 2) { box($i$) }" ())
    ("argument in a show rule's function" "#show heading: it => box($h$)" ())
    ("in a function passed to a method" "#(1, 2).map(n => $#n$)" ()))
  "Typst cases: (NAME INPUT EXPECTED).")

(ert-deftest typst-overlay-test-typst-detection ()
  "The Typst analyzer detects exactly the expected equations."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--run-cases #'typst-overlay-test--setup-typst
                                 typst-overlay-test--typst-cases))

;; Calls are drawn whole if the function comes from a package that draws.
;; Otherwise only the math in them is drawn.

(defconst typst-overlay-test--drawing-imports
  "#import \"@preview/cetz:0.0.1\"\n#import \"@preview/fletcher:0.0.1\": diagram\n\n"
  "Code before each text in the tests of drawings.")

(defconst typst-overlay-test--drawing-cases
  '(;; Drawn
    ("nested math" "#diagram($ A -> B $) and $x$"
     ("$ A -> B $" "$x$") ("#diagram($ A -> B $)" "$x$"))
    ("name with a field, math in code"
     "#cetz.canvas({\n  import cetz.draw: *\n  content((0, 0), [$x$])\n})\n$y$"
     ("$x$" "$y$")
     ("#cetz.canvas({\n  import cetz.draw: *\n  content((0, 0), [$x$])\n})" "$y$"))
    ("content after the arguments" "#diagram(debug: 1)[$x$]"
     ("$x$") ("#diagram(debug: 1)[$x$]"))
    ("in a content block" "#align(center)[#diagram($x$)]" ("$x$") ("#diagram($x$)"))
    ("in another drawing" "#diagram[#diagram($x$) $y$]"
     ("$x$" "$y$") ("#diagram[#diagram($x$) $y$]"))
    ("with a function in it" "#diagram(n => $#n$)" () ("#diagram(n => $#n$)"))
    ("broken equation in it" "#diagram($a$, $frac(1, 2$) and $b$"
     ("$a$" "$frac(1, 2$" "$b$") ("#diagram($a$, $frac(1, 2$)" "$b$"))
    ("as an argument, beside math" "#figure(diagram($x$), caption: [$c$])"
     ("$x$" "$c$") ("diagram($x$)" "$c$"))
    ("as a named argument" "#f(body: cetz.canvas($x$))" ("$x$") ("cetz.canvas($x$)"))
    ("as an argument of an argument" "#align(center, box(diagram($x$)[$y$]))"
     ("$x$" "$y$") ("diagram($x$)[$y$]"))
    ("in an array" "#f((diagram($x$), $y$))" ("$x$" "$y$") ("diagram($x$)" "$y$"))
    ("as an argument of another drawing" "#diagram(diagram($x$))"
     ("$x$") ("#diagram(diagram($x$))"))
    ("broken equation in an argument" "#figure(diagram($frac(1, 2$)) and $b$"
     ("$frac(1, 2$" "$b$") ("diagram($frac(1, 2$)" "$b$"))
    ("after a broken equation" "$frac(1, 2$ and #diagram($x$)"
     ("$frac(1, 2$" "$x$") ("$frac(1, 2$" "#diagram($x$)"))
    ;; Not drawn
    ("in math, which is drawn" "$ x #diagram($y$) $"
     ("$ x #diagram($y$) $") ("$ x #diagram($y$) $"))
    ("in math that is not drawn" "#let f = $x #[#diagram($y$)]$" () ())
    ("other names" "#diagrams($x$) #canvas($y$) #f.diagram($z$)"
     ("$x$" "$y$" "$z$") ("$x$" "$y$" "$z$"))
    ("no call" "#diagram $x$" ("$x$") ("$x$"))
    ("field of a call" "#diagram($x$).body #f(diagram($x$).body)" () ())
    ("as an argument in math" "$ #box(diagram($x$)) $"
     ("$ #box(diagram($x$)) $") ("$ #box(diagram($x$)) $"))
    ("as an argument in a function" "#f(x => box(diagram($x$)))" () ())
    ("as an argument in #let" "#let d = box(diagram($x$))" () ())
    ("as an argument in #set" "#set page(header: diagram($x$))" () ())
    ("as an argument in #set: its content is" "#set page(header: diagram([$x$]))" ("$x$") ("$x$"))
    ("as an argument in code: its content is" "#{ box(diagram([$x$])) }" ("$x$") ("$x$"))
    ("bound by #let" "#let d = diagram($x$)" () ())
    ("in a function" "#let f(x) = [#diagram($x$)]" () ())
    ("in a show rule's function" "#show heading: it => [#diagram($x$)]" () ())
    ("in a for loop" "#for i in range(3) [#diagram($i$)]" () ())
    ("in a while loop" "#while false [#diagram($w$)]" () ())
    ("in a code block" "#{ diagram($x$) }" () ())
    ("after a parse error" "$a$\n#let broken = (\n#diagram($x$)" ("$a$") ("$a$"))
    ("unfinished" "$a$ and #diagram($x$, edge(\"->\")\n\nText $b$" ("$a$") ("$a$")))
  "Drawing cases: (NAME INPUT EXPECTED-WITHOUT EXPECTED-WITH).
The last two are what is found without and with
`typst-overlay-test--drawing-imports' before INPUT.")

(defconst typst-overlay-test--drawing-import-cases
  '(("the package" "#import \"@preview/cetz:0.0.1\"\n#cetz.canvas($x$) #canvas($y$)"
     ("#cetz.canvas($x$)" "$y$"))
    ("the package, renamed"
     "#import \"@preview/cetz:0.0.1\" as c\n#c.canvas($x$) #cetz.canvas($y$)"
     ("#c.canvas($x$)" "$y$"))
    ("the function" "#import \"@preview/cetz:0.0.1\": draw, canvas\n#canvas($x$) #cetz.canvas($y$)"
     ("#canvas($x$)" "$y$"))
    ("the function, renamed"
     "#import \"@preview/cetz:0.0.1\": canvas as cv\n#cv($x$) #canvas($y$)"
     ("#cv($x$)" "$y$"))
    ("everything" "#import \"@preview/fletcher:0.0.1\": *\n#diagram($x$)" ("#diagram($x$)"))
    ("both, over lines"
     "#import \"@preview/fletcher:0.0.1\" as fl: (\n  node, // a node\n  diagram,\n)\n#diagram($x$) #fl.diagram($y$)"
     ("#diagram($x$)" "#fl.diagram($y$)"))
    ("from the module" "#import \"@preview/cetz:0.0.1\" as c\n#import c: canvas\n#canvas($x$)"
     ("#canvas($x$)"))
    ("another namespace" "#import \"@local/cetz:0.0.1\": canvas\n#canvas($x$)" ("#canvas($x$)"))
    ;; Not drawn
    ("another function" "#import \"@preview/cetz:0.0.1\": draw\n#draw($x$) #canvas($y$)"
     ("$x$" "$y$"))
    ("a function of a module" "#import \"@preview/cetz:0.0.1\": draw.canvas\n#canvas($x$)"
     ("$x$"))
    ("another package" "#import \"@preview/cetz-plot:0.0.1\": canvas\n#canvas($x$)" ("$x$"))
    ("a file" "#import \"cetz.typ\": canvas\n#canvas($x$)" ("$x$"))
    ("in code" "#{ import \"@preview/cetz:0.0.1\": canvas }\n#canvas($x$)" ("$x$"))
    ("in a comment" "// #import \"@preview/cetz:0.0.1\": canvas\n#canvas($x$)" ("$x$")))
  "Import cases: (NAME INPUT EXPECTED).")

(defconst typst-overlay-test--drawing-let-cases
  '(("a function" "#let fig(r) = cetz.canvas($#r$)\n#fig(1) and #fig(2)" ("#fig(1)" "#fig(2)"))
    ("a drawing" "#let d = diagram($x$)\n#d and $y$" ("#d" "$y$"))
    ("another name" "#let canvas = cetz.canvas\n#canvas($x$)" ("#canvas($x$)"))
    ("some arguments set" "#let dia = diagram.with(debug: 1)\n#dia($x$)" ("#dia($x$)"))
    ("through others" "#let a(x) = diagram(x)\n#let b = a\n#let c = b($x$)\n#c" ("#c"))
    ("as arguments" "#let fig(r) = diagram(r)\n#let d = fig(1)\n#figure(fig(2), caption: [$c$])\n#f(d, body: d)"
     ("fig(2)" "$c$" "d" "d"))
    ("in its block" "#box[#let d = diagram($x$)\n#d]" ("#d"))
    ;; Not drawn
    ("not directly a drawing"
     "#let a(x) = [#diagram(x)]\n#let b(x) = box(diagram(x))\n#let c(x) = { diagram(x) }\n#a($x$) #b($y$) #c($z$)"
     ("$x$" "$y$" "$z$"))
    ("the function itself" "#let fig(r) = diagram(r)\n#fig and #f(fig)" ())
    ("a drawing's field" "#let d = diagram($x$)\n#d.body" ())
    ("outside its block" "#box[#let fig(r) = diagram(r)]\n#fig($x$)" ("$x$"))
    ("before it" "#fig($x$)\n#let fig(r) = diagram(r)" ("$x$"))
    ("defined again" "#let fig(r) = diagram(r)\n#fig($x$)\n#let fig(r) = [#r]\n#fig($y$)"
     ("#fig($x$)" "$y$"))
    ("hidden in a block" "#let fig(r) = diagram(r)\n#box[#let fig(r) = [#r]\n#fig($x$)]\n#fig($y$)"
     ("$x$" "#fig($y$)"))
    ("the package's name taken" "#let diagram(x) = [#x]\n#diagram($x$)" ("$x$"))
    ("in code" "#{ let fig(r) = diagram(r) }\n#fig($x$)" ("$x$"))
    ("as a parameter" "#let d = diagram($x$)\n#let f(d) = d\n#let g(diagram: 1) = diagram(2)\n#f($y$) #g($z$)"
     ("$y$" "$z$"))
    ("imported in a block" "#box[#import \"@preview/cetz:0.0.1\": canvas\n#canvas($x$)]\n#canvas($y$)"
     ("#canvas($x$)" "$y$"))
    ("as names of arguments" "#let d = diagram($x$)\n#let f(d) = [#d]\n#f(d: $y$)" ("$y$")))
  "Cases of names defined with #let: (NAME INPUT EXPECTED).
`typst-overlay-test--drawing-imports' comes before INPUT.")

(defconst typst-overlay-test--table-cases
  '(("with math in it" "#table(columns: 2, $x$, [$y$]) and $z$"
     ("#table(columns: 2, $x$, [$y$])" "$z$"))
    ("without math" "#table[a][b]" ("#table[a][b]"))
    ("in a figure" "#figure(table($x$), caption: [$c$])" ("table($x$)" "$c$"))
    ("with a function in it" "#table(..range(3).map(n => $#n$))"
     ("#table(..range(3).map(n => $#n$))"))
    ("in another table" "#table(table($x$), $y$)" ("#table(table($x$), $y$)"))
    ("broken equation in it" "#table($a$, $frac(1, 2$) and $b$"
     ("#table($a$, $frac(1, 2$)" "$b$"))
    ("by its full name" "#std.table($x$)" ("#std.table($x$)"))
    ("by another name" "#let t = table($x$)\n#let three = table.with(columns: 3)\n#t #three($y$)"
     ("#t" "#three($y$)"))
    ;; Not drawn
    ("in math, which is drawn" "$ #table($x$) $" ("$ #table($x$) $"))
    ("a part of one" "#table.cell($x$)" ("$x$"))
    ("in a function" "#let f(x) = [#table($x$)]" ())
    ("in a for loop" "#for i in range(3) [#table($i$)]" ())
    ("in a #set rule" "#set table(stroke: none)" ())
    ("in a #show rule" "#show table: set text(red)" ())
    ("the name taken" "#let table(x) = [#x]\n#table($x$)" ("$x$"))
    ("unfinished" "$a$ and #table($x$, $y$\n\nText $b$" ("$a$")))
  "Table cases: (NAME INPUT EXPECTED).")

(ert-deftest typst-overlay-test-table-detection ()
  "Tables are drawn whole, by the same rules as drawings."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--run-cases #'typst-overlay-test--setup-typst
                                 typst-overlay-test--table-cases)
  (typst-overlay-test--run-cases #'typst-overlay-test--setup-org
                                 '(("org" "#table($x$)" ("$x$")))))

(ert-deftest typst-overlay-test-drawing-detection ()
  "Calls of functions from packages that draw are drawn, in Typst buffers only."
  (skip-unless (treesit-language-available-p 'typst))
  (pcase-dolist (`(,name ,input ,without ,with) typst-overlay-test--drawing-cases)
    (typst-overlay-test--run-cases
     #'typst-overlay-test--setup-typst
     `((,name ,input ,without)
       (,name ,(concat typst-overlay-test--drawing-imports input) ,with))))
  (typst-overlay-test--run-cases #'typst-overlay-test--setup-typst
                                 typst-overlay-test--drawing-import-cases)
  (pcase-dolist (`(,name ,input ,expected) typst-overlay-test--drawing-let-cases)
    (typst-overlay-test--run-cases
     #'typst-overlay-test--setup-typst
     `((,name ,(concat typst-overlay-test--drawing-imports input) ,expected))))
  (typst-overlay-test--run-cases
   #'typst-overlay-test--setup-org
   '(("org" "#+begin_export typst\n#import \"@preview/fletcher:0.0.1\": diagram\n#+end_export\n\n#diagram($x$)"
      ("$x$")))))

;;; Preludes

(defconst typst-overlay-test--prelude-cases
  '(("top-level #let" "#let k = 1\n$k$" (("$k$" "#let k = 1")))
    ("#let in a content block"
     "#enum(\n  enum.item[\n    #let f(x) = $#x$\n    $f(1)$\n  ],\n)"
     (("$f(1)$" "#let f(x) = $#x$")))
    ("#let does not leave its content block"
     "#box[#let k = 1\n$k$]\n$k$"
     (("$k$" "#let k = 1") ("$k$" "")))
    ("#let under a heading reaches later sections"
     "=== A\n#let k = 1\n$k$\n=== B\n$k$"
     (("$k$" "#let k = 1") ("$k$" "#let k = 1")))
    ("#let in a block under a heading"
     "=== A\n#box[#let k = 1\n$k$]\n=== B\n$k$"
     (("$k$" "#let k = 1") ("$k$" "")))
    ("top-level and block #let"
     "#let a = 1\n#box[#let b = 2\n$a + b$]"
     (("$a + b$" "#let a = 1\n\n#let b = 2")))
    ("#include draws the file, and defines nothing"
     "#import \"n.typ\": *\n#include \"part.typ\"\n$x$"
     (("$x$" "#import \"n.typ\": *")))
    ("calls named like a keyword are not preludes"
     "#let lettuce = 1\n#lettuce\n#importance\n#include-me\n$lettuce$"
     (("$lettuce$" "#let lettuce = 1")))
    ("only the #let an equation names"
     "#let k = 1\n#let f(x) = $#x$\n#let K = 2\n$k$ $f(1)$ $x$"
     (("$k$" "#let k = 1") ("$f(1)$" "#let f(x) = $#x$") ("$x$" "")))
    ("#let named by another that is used"
     "#let a = 1\n#let b = 2\n#let c = a\n#let d = c\n$d$"
     (("$d$" "#let a = 1\n\n#let c = a\n\n#let d = c")))
    ("a #let sees only those before it"
     "#let a = 1\n#let c = a\n#let a = 2\n$c$"
     (("$c$" "#let a = 1\n\n#let c = a")))
    ("a name next to _ or - in math"
     "#let norm = 1\n$f_norm$ $norm-x$"
     (("$f_norm$" "#let norm = 1") ("$norm-x$" "#let norm = 1")))
    ("code whose names are not known is kept, with what it names"
     "#let p = \"n.typ\"\n#let q = 1\n#let r = 2\n#let s = 3\n#import p: *\n#let (a, b) = (q, 2)\n#let _ = r\n$x$"
     (("$x$" "#let p = \"n.typ\"\n\n#let q = 1\n\n#let r = 2\n\n#import p: *\n\n#let (a, b) = (q, 2)\n\n#let _ = r")))
    ("#set rules for math, in order, with what they name"
     "#let d = \"[\"\n#set math.mat(delim: d)\n#let k = 1\n#set math.vec(\n  delim: \"[\",\n)\n$k$"
     (("$k$" "#let d = \"[\"\n\n#set math.mat(delim: d)\n\n#let k = 1\n\n#set math.vec(\n  delim: \"[\",\n)")))
    ("#set rules for tables, for all but equations"
     "#set table(stroke: none)\n#set table.cell(inset: 1pt)\n#set tables(1)\n$x$ #table($y$)"
     (("$x$" "")
      ("#table($y$)" "#set table(stroke: none)\n\n#set table.cell(inset: 1pt)")))
    ("#set rule after the table got its name"
     "#let t = table($x$)\n#let s = none\n#set table(stroke: s)\n#t"
     (("#t" "#let t = table($x$)\n\n#let s = none\n\n#set table(stroke: s)")))
    ("#set does not leave its content block"
     "#box[#set math.mat(delim: \"[\")\n$x$]\n$x$"
     (("$x$" "#set math.mat(delim: \"[\")") ("$x$" "")))
    ("other rules are not preludes"
     "#set math.equation(numbering: \"(1)\")\n#set text(red)\n#show math.equation: set text(red)\n#set mathematics.mat(delim: \"[\")\n$x$"
     (("$x$" ""))))
  "Prelude cases: (NAME INPUT ((EQUATION PRELUDE) ...)).")

(defun typst-overlay-test--run-prelude-cases (setup cases)
  "Check every prelude case in CASES, preparing each buffer with SETUP."
  (dolist (case cases)
    (pcase-let ((`(,name ,input ,expected) case))
      (with-temp-buffer
        (insert input)
        (funcall setup)
        (let ((elements (typst-overlay--snapshot
                         (funcall typst-overlay--analyzer))))
          (should (equal (list name expected)
                         (list name
                               (mapcar (lambda (element)
                                         (list (typst-overlay-element-text element)
                                               (typst-overlay-element-prelude-text element)))
                                       elements)))))))))

(ert-deftest typst-overlay-test-typst-prelude ()
  "Each equation gets the code in scope before it that it needs as its prelude."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--run-prelude-cases #'typst-overlay-test--setup-typst
                                         typst-overlay-test--prelude-cases))

(defconst typst-overlay-test--org-prelude-cases
  '(("export block before an equation"
     "#+begin_export typst\n#let k = 1\n#+end_export\n\n$k$"
     (("$k$" "#let k = 1")))
    ("export block after an equation"
     "$k$\n\n#+begin_export typst\n#let k = 1\n#+end_export"
     (("$k$" "")))
    ("blocks add up, in any case"
     "#+begin_export typst\n#let a = 1\n#+end_export\n\n$a$\n\n#+BEGIN_EXPORT typst\n#import \"n.typ\": *\n#+END_EXPORT\n\n$a$"
     (("$a$" "#let a = 1") ("$a$" "#let a = 1\n\n#import \"n.typ\": *")))
    ("only #let, #import and #set math, at top level"
     "#+begin_export typst\n#set text(red)\n#set math.mat(delim: \"[\")\n#include \"part.typ\"\n#box[#let s = 2]\n#let k = 1\n#+end_export\n\n$k$"
     (("$k$" "#set math.mat(delim: \"[\")\n\n#let k = 1")))
    ("other blocks are not preludes"
     "#+begin_src typst\n#let k = 1\n#+end_src\n\n#+begin_export latex\n#let k = 1\n#+end_export\n\n$k$"
     (("$k$" ""))))
  "Org prelude cases: (NAME INPUT ((EQUATION PRELUDE) ...)).")

(ert-deftest typst-overlay-test-org-parse-cost ()
  "Each equation is parsed from its own line, not the rest of its paragraph.
A table has no blank lines, so it is one paragraph: parsing to its end
from every $ made a refresh grow with the square of its rows."
  (skip-unless (treesit-language-available-p 'typst))
  (with-temp-buffer
    (insert "| Name | Formula |\n|------+---------|\n"
            (mapconcat (lambda (i) (format "| f%d | $x_%d^2$ |" i i))
                       (number-sequence 1 100) "\n")
            "\n")
    (typst-overlay-test--setup-org)
    (let ((parsed 0))
      (cl-letf* ((math-end (symbol-function 'typst-overlay--math-end))
                 ((symbol-function 'typst-overlay--math-end)
                  (lambda (beg limit)
                    (cl-incf parsed (- limit beg))
                    (funcall math-end beg limit))))
        (should (= (length (typst-overlay-analysis-render-nodes
                            (typst-overlay--analyze-org)))
                   100)))
      (should (< parsed (* 2 (buffer-size)))))))

(ert-deftest typst-overlay-test-org-prelude ()
  "Each org equation gets the code of the Typst export blocks before it."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--run-prelude-cases #'typst-overlay-test--setup-org
                                         typst-overlay-test--org-prelude-cases))

;;; Requirements

(cl-defun typst-overlay-test--enable-error (has-typst has-grammar
                                                     &optional (has-svg t))
  "Enable the mode with HAS-TYPST, HAS-GRAMMAR and HAS-SVG faked.
Return the `user-error' message and whether the mode stayed on."
  (with-temp-buffer
    (org-mode)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (&rest _) (and has-typst "/usr/bin/typst")))
              ((symbol-function 'treesit-language-available-p)
               (lambda (&rest _) has-grammar))
              ((symbol-function 'image-type-available-p)
               (lambda (&rest _) has-svg)))
      (list (condition-case err
                (progn (typst-overlay-mode 1) nil)
              (user-error (cadr err)))
            typst-overlay-mode))))

(ert-deftest typst-overlay-test-missing-svg-support ()
  "Without SVG support in Emacs the mode refuses to turn on."
  (pcase-let ((`(,message ,mode) (typst-overlay-test--enable-error t t nil)))
    (should (string-match-p "SVG" message))
    (should-not mode)))

(ert-deftest typst-overlay-test-missing-typst ()
  "Without the typst binary the mode refuses to turn on."
  (pcase-let ((`(,message ,mode) (typst-overlay-test--enable-error nil t)))
    (should (string-match-p "typst not found" message))
    (should-not mode)))

(ert-deftest typst-overlay-test-missing-grammar ()
  "Without the Typst grammar the mode refuses to turn on."
  (pcase-let ((`(,message ,mode) (typst-overlay-test--enable-error t nil)))
    (should (string-match-p "grammar not found" message))
    (should (string-match-p (regexp-quote typst-overlay--grammar-url) message))
    (should-not mode)))

;;; Elements

(defun typst-overlay-test--element (beg text &optional prelude)
  "Return an element for TEXT starting at BEG.
PRELUDE, if non-nil, is the code of its prelude."
  (typst-overlay--make-element
   (make-typst-overlay-render-node :beg beg
                                   :end (+ beg (length text))
                                   :text text
                                   :text-hash (md5 text))
   (and prelude
        (list (make-typst-overlay-code-node :beg 1 :end (1+ (length prelude))
                                            :text prelude)))))

;;; Async placement

;; While an equation compiles, the buffer may be edited.  Each case is
;; (NAME EDIT EXPECTED): EDIT is (insert POS STRING), (delete BEG END)
;; or nil, applied to "Text $a + b$ end." after the render started.
;; EXPECTED is where the result is placed, (BEG . END), or nil if the
;; equation's text changed.

(defconst typst-overlay-test--relocate-cases
  '(("no edit" nil (6 . 13))
    ("typed before the line" (insert 1 "INSERTED ") (15 . 22))
    ("typed right before $" (insert 6 "XX") (8 . 15))
    ("typed right after $" (insert 13 "YY") (6 . 13))
    ("deleted text before" (delete 1 6) (1 . 8))
    ("edited inside" (insert 12 " + c") nil)
    ("deleted the equation" (delete 6 13) nil))
  "Relocation cases: (NAME EDIT EXPECTED).")

(defun typst-overlay-test--finish (beg text edit error)
  "Finish compiling TEXT at BEG after EDIT, with ERROR or an image.
Return its record.  EDIT is as in `typst-overlay-test--relocate-cases'."
  (let* ((record (typst-overlay--make-record (typst-overlay-test--element beg text)))
         (job (make-typst-overlay-job :element (typst-overlay-record-element record)
                                      :records (list record))))
    (pcase edit
      (`(insert ,pos ,string) (goto-char pos) (insert string))
      (`(delete ,beg ,end) (delete-region beg end)))
    (typst-overlay--finish-job job (typst-overlay--make-artifact-cache) error)
    record))

(ert-deftest typst-overlay-test-relocate ()
  "A finished render is placed where its equation is now."
  (dolist (case typst-overlay-test--relocate-cases)
    (pcase-let ((`(,name ,edit ,expected) case))
      (with-temp-buffer
        (insert "Text $a + b$ end.")
        (let ((overlay (typst-overlay-record-overlay
                        (typst-overlay-test--finish 6 "$a + b$" edit "error"))))
          (should (equal (list name expected)
                         (list name
                               (and (overlay-buffer overlay)
                                    (cons (overlay-start overlay)
                                          (overlay-end overlay)))))))))))

;;; Compile errors

(defconst typst-overlay-test--error-summary-cases
  '(("real typst output"
     "error: unknown variable: ac\n  ┌─ <stdin>:4:1\n  │\n4 │ $ac$\n  │  ^^\n  │\n  = hint: try adding spaces between each letter: `a c`\n"
     "unknown variable: ac")
    ("short diagnostic format"
     "<stdin>:5:3: error: unknown variable: ac\n"
     "unknown variable: ac")
    ("warning before the error"
     "warning: unused import\nerror: expected expression\n"
     "expected expression")
    ("no error prefix" "\n  something odd happened\n" "something odd happened")
    ("no output" "" "Compilation failed"))
  "Error summary cases: (NAME OUTPUT EXPECTED).")

(ert-deftest typst-overlay-test-error-summary ()
  "The first error line is extracted from typst's output."
  (dolist (case typst-overlay-test--error-summary-cases)
    (pcase-let ((`(,name ,output ,expected) case))
      (should (equal (list name expected)
                     (list name (typst-overlay--compile-error-summary output)))))))

(ert-deftest typst-overlay-test-render-failure ()
  "A failed render underlines the equation, unless it is outdated."
  (with-temp-buffer
    (insert "Bad $ac$ end.")
    (let* ((record (typst-overlay-test--finish 5 "$ac$" nil "unknown variable: ac"))
           (overlay (typst-overlay-record-overlay record)))
      (should (eq (typst-overlay-record-state record) 'failed))
      (should (equal (buffer-substring (overlay-start overlay) (overlay-end overlay))
                     "$ac$"))
      (should (eq (overlay-get overlay 'face) 'typst-overlay-error))
      (should (equal (overlay-get overlay 'typst-overlay-error)
                     "unknown variable: ac")))
    ;; Text changed while compiling: nothing to underline.
    (remove-overlays)
    (typst-overlay-test--finish 5 "$ac$" '(insert 6 "b") "x")
    (should-not (typst-overlay-test--overlay-list 'typst-overlay-error))))

(ert-deftest typst-overlay-test-eldoc ()
  "ElDoc shows the error of the failed equation at point."
  (with-temp-buffer
    (insert "Bad $ac$ end.")
    (typst-overlay-test--finish 5 "$ac$" nil "unknown variable: ac")
    (cl-flet ((doc ()
                (let (result)
                  (typst-overlay--eldoc
                   (lambda (&rest args) (setq result args)))
                  result)))
      (goto-char 6)
      (should (equal (doc) '("unknown variable: ac" :thing "Typst" :face error)))
      (goto-char 1)
      (should-not (doc))
      ;; Not where Flymake already shows a diagnostic.
      (goto-char 6)
      (setq-local flymake-mode t)
      (cl-letf (((symbol-function 'flymake-diagnostics)
                 (lambda (&rest _) '(diagnostic))))
        (should-not (doc))))))

(ert-deftest typst-overlay-test-batch-source ()
  "Each job's recorded lines match its block in the batch source."
  (let ((typst-overlay-extra-prelude "#let k = 1")
        (jobs (list (make-typst-overlay-job
                     :element (typst-overlay-test--element 1 "$a$" "#let f = 2"))
                    (make-typst-overlay-job
                     :element (typst-overlay-test--element 10 "$\nb\n$")))))
    (pcase-let* ((`(,source . ,lines) (typst-overlay--batch-source jobs))
                 (source-lines (vconcat (split-string source "\n"))))
      (cl-flet ((line (n) (aref source-lines (1- n))))
        (should (= (length lines) 2))
        (pcase-let ((`(,first ,second) lines))
          ;; Each prelude is checked before the first job with it.
          (pcase-let ((`(,beg . ,end) (typst-overlay-job-lines-check first)))
            (should (equal (line beg) "#let typst-overlay-prelude = ["))
            (should (equal (line (1- end)) "#let f = 2"))
            (should (= (1+ end) (typst-overlay-job-lines-beg first))))
          (should (equal (line (typst-overlay-job-lines-beg first)) "#["))
          (should (equal (line (typst-overlay-job-lines-end first)) "]"))
          (should (equal (line (1+ (typst-overlay-job-lines-end first)))
                         "#pagebreak()"))
          (should (equal (line (1- (car (typst-overlay-job-lines-check second))))
                         "#pagebreak()"))
          (should (equal (line (- (typst-overlay-job-lines-end second) 3)) "$]"))
          (should (equal (line (typst-overlay-job-lines-end second)) "]")))))))

(ert-deftest typst-overlay-test-job-block-drawing ()
  "Only drawings get Typst's default text edges, and room for their labels."
  (pcase-dolist (`(,text ,drawing) '(("$x$" nil) ("#diagram($x$)" t) ("diagram($x$)" t)))
    (let ((block (typst-overlay--job-block (typst-overlay-test--element 1 text)
                                           "#let k = 1\n")))
      (should (string-search (if drawing "= [#diagram($x$)]" "= [$x$]") block))
      (should (eq drawing (string-prefix-p "#[\n#set text(top-edge: \"cap-height\""
                                           block)))
      (should (eq drawing (and (string-search "#typst-overlay-drawing(" block) t)))
      (should (eq drawing (and (string-search "#show table: " block) t)))
      (should (eq (not drawing)
                  (and (string-search "#typst-overlay-depth(" block) t))))))

(ert-deftest typst-overlay-test-root-paths ()
  "Relative import paths are rewritten from the project root."
  (cl-flet ((rebase (prelude)
              (typst-overlay--root-paths prelude "/p/sub/" "/p/")))
    (should (equal (rebase "#import \"defs.typ\": f") "#import \"/sub/defs.typ\": f"))
    (should (equal (rebase "#import \"../common.typ\"") "#import \"/common.typ\""))
    (should (equal (rebase "#include \"part.typ\"") "#include \"/sub/part.typ\""))
    (should (equal (rebase "#table(image(\"a.png\"), image(\n  \"../b.png\", width: 1cm))")
                   "#table(image(\"/sub/a.png\"), image(\n  \"/b.png\", width: 1cm))"))
    (should (equal (rebase "#let d = csv(\"d.csv\")\n#table(image(width: 1cm, \"a.png\"))")
                   "#let d = csv(\"/sub/d.csv\")\n#table(image(width: 1cm, \"/sub/a.png\"))"))
    ;; Packages, absolute paths and paths outside the root are kept.
    (dolist (prelude '("#import \"@preview/physica:0.9.5\": *"
                       "#import \"/common.typ\""
                       "#image(\"/a.png\")"
                       "#my-image(\"a.png\")"
                       "#image(logo, format: \"png\")"
                       "#import \"../../outside.typ\""
                       "#let path = \"defs.typ\""))
      (should (equal (rebase prelude) prelude)))
    ;; Nothing to rewrite when the file is in the root.
    (should (equal (typst-overlay--root-paths "#import \"defs.typ\"" "/p/" "/p/")
                   "#import \"defs.typ\""))))

(ert-deftest typst-overlay-test-project-root ()
  "Batches run from the project root, with imports rewritten to it."
  (let* ((root (file-name-as-directory (make-temp-file "typst-overlay-test-" t)))
         (sub (expand-file-name "sub/" root))
         (project-vc-extra-root-markers '(".typst-overlay-test-root"))
         compiled)
    (unwind-protect
        (progn
          (make-directory sub)
          (write-region "" nil (expand-file-name ".typst-overlay-test-root" root))
          (should (equal (typst-overlay--project-root sub) root))
          ;; Outside a project, the folder itself.
          (should (equal (typst-overlay--project-root temporary-file-directory)
                         temporary-file-directory))
          (cl-letf (((symbol-function 'typst-overlay--compile-async)
                     (lambda (source _dir _callback)
                       (setq compiled (cons source default-directory)))))
            (with-temp-buffer
              (setq buffer-file-name (expand-file-name "main.typ" sub))
              (typst-overlay--run-batch
               (list (make-typst-overlay-job
                      :element (typst-overlay-test--element
                                30 "$a$" "#import \"../common.typ\": a")
                      :svg-path (expand-file-name "a.svg" root)))
               nil (current-buffer) typst-overlay--session)
              (set-buffer-modified-p nil)))
          (should (equal (cdr compiled) root))
          (should (string-search "#import \"/common.typ\": a" (car compiled))))
      (delete-directory root t))))

(ert-deftest typst-overlay-test-failed-jobs ()
  "An error is traced to its job, or to every job sharing a prelude."
  (let* ((typst-overlay-extra-prelude "")
         (make (lambda (beg text &optional prelude)
                 (make-typst-overlay-job
                  :element (typst-overlay-test--element beg text prelude))))
         (jobs (list (funcall make 1 "$a$")
                     (funcall make 10 "$b$")
                     (funcall make 20 "$c$" "#let f = 2")
                     (funcall make 30 "$d$" "#let f = 2")))
         (lines (cdr (typst-overlay--batch-source jobs))))
    (cl-flet ((failed (job-index field)
                (mapcar (lambda (job)
                          (typst-overlay-element-text (typst-overlay-job-element job)))
                        (typst-overlay--failed-jobs
                         jobs lines (funcall field (nth job-index lines))))))
      ;; An error on a job's "#[" line belongs to that job only, even
      ;; when it has no prelude.
      (should (equal (failed 1 #'typst-overlay-job-lines-beg) '("$b$")))
      ;; An error in its block belongs to that job only, even on a
      ;; line of its prelude.
      (should (equal (failed 2 #'typst-overlay-job-lines-end) '("$c$")))
      (should (equal (failed 3 (lambda (lines) (1+ (typst-overlay-job-lines-beg lines))))
                     '("$d$")))
      ;; An error in the check of a prelude fails every job sharing it.
      (should (equal (failed 2 (lambda (lines) (car (typst-overlay-job-lines-check lines))))
                     '("$c$" "$d$")))
      (should-not (typst-overlay-job-lines-check (nth 3 lines))))))

(ert-deftest typst-overlay-test-job-error ()
  "A job's error is the innermost one reported within its lines."
  (let ((errors (typst-overlay--compile-errors
                 (concat "<stdin>:10:1: error: unclosed delimiter\n"
                         "<stdin>:11:0: error: unclosed delimiter\n"
                         "<stdin>:11:2: error: unclosed string\n"
                         "<stdin>:20:3: error: elsewhere\n"
                         "other.typ:1:1: error: in an imported file\n"))))
    (should (equal errors '((10 . "unclosed delimiter")
                            (11 . "unclosed delimiter")
                            (11 . "unclosed string")
                            (20 . "elsewhere"))))
    (should (equal (typst-overlay--job-error
                    errors (make-typst-overlay-job-lines :beg 10 :end 12))
                   "unclosed string"))
    (should-not (typst-overlay--job-error
                 errors (make-typst-overlay-job-lines :beg 13 :end 15)))))

(defun typst-overlay-test--error-at (marker message)
  "Return a fake typst that fails at the first line containing MARKER.
MESSAGE is the error it reports there."
  (lambda (source)
    (let ((index (cl-position-if (lambda (line) (string-search marker line))
                                 (split-string source "\n"))))
      (and index (format "<stdin>:%d:1: error: %s\n" (1+ index) message)))))

(defun typst-overlay-test--source-equations (source)
  "Return the equation texts in batch SOURCE, one per page, in order."
  (let ((start 0) equations)
    (while (string-match "^#let typst-overlay-math = \\[\\(\\(?:.\\|\n\\)*?\\)]\n#\\(?:typst-overlay-drawing(typst-overlay-math)\\|typst-overlay-math\\)$"
                         source start)
      (push (match-string 1 source) equations)
      (setq start (match-end 0)))
    (nreverse equations)))

(defun typst-overlay-test--page-count (source)
  "Return how many pages batch SOURCE produces, one per equation."
  (length (typst-overlay-test--source-equations source)))

(defvar typst-overlay-test--typst-version "typst 0.15.1 (test)"
  "What the fake typst of `typst-overlay-test--with-batches' says it is.")

(defvar typst-overlay-test--setup #'typst-overlay-test--setup-org
  "Function preparing the buffer of `typst-overlay-test--with-batches'.")

(defmacro typst-overlay-test--with-batches (text behavior &rest body)
  "Enable the mode on a file with TEXT, compiling with a fake typst.
It is an org file, unless `typst-overlay-test--setup' says otherwise.
BEHAVIOR is called with each batch source and returns nil to succeed
or typst's error output to fail.  Each SVG written names the equation
it was rendered from.  Within BODY, `run-compiles' runs pending
compiles until none are left, the newest first if given a non-nil
argument.  `batches' lists the page counts of every compile started,
and `compiled' the equations compiled, in order."
  (declare (indent 2))
  `(let ((dir (make-temp-file "typst-overlay-test-" t))
         (pending nil)
         (batches nil)
         (compiled nil)
         (typst-overlay--undrawable (make-hash-table :test #'equal))
         (behavior ,behavior))
     (unwind-protect
         (cl-letf (((symbol-value 'typst-overlay-cache-directory)
                    (expand-file-name "cache/" dir))
                   ((symbol-function 'executable-find)
                    (lambda (&rest _) "/usr/bin/typst"))
                   ((symbol-function 'typst-overlay--typst-version)
                    (lambda () typst-overlay-test--typst-version))
                   ;; CI's Emacs may lack SVG support; no real image is needed.
                   ((symbol-function 'image-type-available-p)
                    (lambda (&rest _) t))
                   ((symbol-function 'create-image)
                    (lambda (data &rest _) (list 'image :type 'svg :data data)))
                   ((symbol-function 'typst-overlay--compile-async)
                    (lambda (source out callback)
                      (setq batches (append batches
                                            (list (typst-overlay-test--page-count
                                                   source))))
                      (setq compiled (append compiled
                                             (typst-overlay-test--source-equations
                                              source)))
                      (setq pending (append pending
                                            (list (list source out callback)))))))
           (with-temp-buffer
             (setq buffer-file-name (expand-file-name "test.org" dir))
             (insert ,text)
             (funcall typst-overlay-test--setup)
             (cl-flet ((run-compiles (&optional newest-first)
                         (when newest-first
                           (setq pending (reverse pending)))
                         (while pending
                           (pcase-let* ((`(,source ,out ,callback) (pop pending))
                                        (output (funcall behavior source)))
                             (unless output
                               (seq-do-indexed
                                (lambda (equation i)
                                  (with-temp-file (expand-file-name
                                                   (format "%d.svg" (1+ i)) out)
                                    (insert "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"1\" height=\"1\"><!-- "
                                            equation " --></svg>")))
                                (typst-overlay-test--source-equations source)))
                             (funcall callback (null output) (or output ""))))))
               (typst-overlay-mode 1)
               ,@body
               (set-buffer-modified-p nil))))
       (delete-directory dir t))))

(defun typst-overlay-test--equations (n)
  "Return org text with N different equations, one per line."
  (mapconcat (lambda (i) (format "Line $x_%d$ here." i))
             (number-sequence 1 n) "\n"))

(defun typst-overlay-test--overlay-list (property)
  "Return the overlays with PROPERTY, in buffer order."
  (sort (seq-filter (lambda (overlay) (overlay-get overlay property))
                    (overlays-in (point-min) (point-max)))
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun typst-overlay-test--overlays (property)
  "Return the texts covered by overlays with PROPERTY, in order."
  (mapcar (lambda (overlay)
            (buffer-substring-no-properties (overlay-start overlay)
                                            (overlay-end overlay)))
          (typst-overlay-test--overlay-list property)))

(ert-deftest typst-overlay-test-batch-split ()
  "Equations are spread evenly over at most the compile limit."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((typst-overlay-max-active-compiles 8))
    (typst-overlay-test--with-batches (typst-overlay-test--equations 20) #'ignore
      (should (equal batches '(3 3 3 3 3 3 2)))
      (run-compiles)
      (should (= (length (typst-overlay-test--overlays 'typst-overlay)) 20))
      (should (= typst-overlay--active-compiles 0)))
    (typst-overlay-test--with-batches (typst-overlay-test--equations 1) #'ignore
      (should (equal batches '(1)))))
  ;; Below 1 counts as 1, rather than compiling nothing.
  (let ((typst-overlay-max-active-compiles 0))
    (typst-overlay-test--with-batches (typst-overlay-test--equations 3) #'ignore
      (should (equal batches '(3)))
      (run-compiles)
      (should (= (length (typst-overlay-test--overlays 'typst-overlay)) 3)))))

(ert-deftest typst-overlay-test-batch-broken-equation ()
  "A broken equation fails on its own; the rest of its batch is retried."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((typst-overlay-max-active-compiles 8))
    (typst-overlay-test--with-batches
        (replace-regexp-in-string "x_5" "BAD" (typst-overlay-test--equations 20))
        (typst-overlay-test--error-at "BAD" "unknown variable: BAD")
      (run-compiles)
      ;; Equation 5 is in the second batch of 3, retried as a batch of 2.
      (should (equal batches '(3 3 3 3 3 3 2 2)))
      (should (= (length (typst-overlay-test--overlays 'typst-overlay)) 19))
      (should (equal (typst-overlay-test--overlays 'typst-overlay-error) '("$BAD$")))
      (should (equal (overlay-get (car (overlays-at (1+ (string-search "$BAD$" (buffer-string)))))
                                  'typst-overlay-error)
                     "unknown variable: BAD")))))

(ert-deftest typst-overlay-test-batch-broken-prelude ()
  "A broken prelude fails every equation sharing it, without retries.
A bad call of a function it defines fails only the equation calling it."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((typst-overlay-max-active-compiles 8)
        (typst-overlay-extra-prelude "#import \"BROKEN.typ\": *"))
    (typst-overlay-test--with-batches (typst-overlay-test--equations 20)
        (typst-overlay-test--error-at "BROKEN" "file not found")
      (run-compiles)
      (should (equal batches '(3 3 3 3 3 3 2)))
      (should (= (length (typst-overlay-test--overlays 'typst-overlay-error)) 20))))
  (let ((typst-overlay-max-active-compiles 8))
    (typst-overlay-test--with-batches
        (concat "#+begin_export typst\n#let f(x) = 1 + x\n#+end_export\n\n"
                (replace-regexp-in-string "x_5" "#f(\"CALL\")"
                                          (typst-overlay-test--equations 20) t t))
        ;; As typst does, report the error where it happens, in the
        ;; body of f, in the block of the equation that calls it.
        (lambda (source)
          (let* ((lines (split-string source "\n"))
                 (call (cl-position-if (lambda (line) (string-search "CALL" line))
                                       lines))
                 (body (and call
                            (cl-position-if (lambda (line) (string-search "#let f" line))
                                            lines :end call :from-end t))))
            (and body (format "<stdin>:%d:13: error: cannot add integer and string\n"
                              (1+ body)))))
      (run-compiles)
      (should (equal (typst-overlay-test--overlays 'typst-overlay-error)
                     '("$#f(\"CALL\")$")))
      (should (= (length (typst-overlay-test--overlays 'typst-overlay)) 19)))))

(ert-deftest typst-overlay-test-batch-untraceable-error ()
  "An error without a location falls back to one compile per equation."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((typst-overlay-max-active-compiles 2))
    (typst-overlay-test--with-batches (typst-overlay-test--equations 4)
        (lambda (source)
          (and (> (typst-overlay-test--page-count source) 1) "error: boom\n"))
      (run-compiles)
      (should (equal batches '(2 2 1 1 1 1)))
      (should (= (length (typst-overlay-test--overlays 'typst-overlay)) 4)))))

(ert-deftest typst-overlay-test-batch-start-fails ()
  "A compile that fails to start shows why, frees its slot, and is retried.
Unlike an error typst reports, it is compiled again at the next
refresh, so the equation is rendered once typst can start."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((typst-overlay-max-active-compiles 1))
    (typst-overlay-test--with-batches "$a$ and $b$." #'ignore
      (run-compiles)
      ;; As when typst is no longer on PATH.
      (cl-letf (((symbol-function 'typst-overlay--compile-async)
                 (lambda (&rest _)
                   (signal 'file-missing '("Searching for program"
                                           "No such file or directory" "typst")))))
        (goto-char (point-min))
        (search-forward "$b$")
        (replace-match "$c$" t t)
        (typst-overlay-refresh)
        (should (equal (typst-overlay-test--shown) '("$a$" "$c$ failed")))
        (should (string-search "typst" (overlay-get (car (typst-overlay-test--overlay-list
                                                          'typst-overlay-error))
                                                    'typst-overlay-error))))
      ;; Typst is back: a refresh compiles $c$, unchanged, and $d$.
      (goto-char (point-min))
      (search-forward "$a$")
      (replace-match "$d$" t t)
      (typst-overlay-refresh)
      (run-compiles)
      (should (equal (typst-overlay-test--shown) '("$d$" "$c$"))))))

(ert-deftest typst-overlay-test-imported-file-changed ()
  "Equations are compiled again when a file they import changes."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((typst-overlay-extra-prelude "#import \"defs.typ\": *"))
    (typst-overlay-test--with-batches "Text $a$ end." #'ignore
      (write-region "#let a = 1" nil (expand-file-name "defs.typ" dir))
      (typst-overlay-refresh)
      (run-compiles)
      (setq compiled nil)
      ;; Unchanged, nothing is compiled.
      (typst-overlay-refresh)
      (run-compiles)
      (should-not compiled)
      (write-region "#let a = 2" nil (expand-file-name "defs.typ" dir))
      (typst-overlay-refresh)
      (run-compiles)
      (should (equal compiled '("$a$"))))))

(ert-deftest typst-overlay-test-imports-hash ()
  "The prelude hash covers the files it imports, from the file or the root."
  (let* ((root (file-name-as-directory (make-temp-file "typst-overlay-test-" t)))
         (sub (expand-file-name "sub/" root))
         (project-vc-extra-root-markers '(".typst-overlay-test-root")))
    (unwind-protect
        (with-temp-buffer
          (make-directory sub)
          (write-region "" nil (expand-file-name ".typst-overlay-test-root" root))
          (setq buffer-file-name (expand-file-name "main.typ" sub))
          (cl-flet ((hash (text)
                      (cdr (typst-overlay--prelude
                            (list (make-typst-overlay-code-node :beg 1 :text text))
                            (typst-overlay--prelude-table))))
                    (write (file text)
                      (write-region text nil (expand-file-name file root))))
            (dolist (text '("#import \"defs.typ\": f" "#include \"/top.typ\""
                            "#let d = csv(\"defs.typ\")" "#let i = image(\"/top.typ\")"))
              (write "sub/defs.typ" "1")
              (write "top.typ" "1")
              (let ((before (hash text)))
                (should (equal (hash text) before))
                (write (if (string-search "defs" text) "sub/defs.typ" "top.typ") "22")
                (should-not (equal (hash text) before))))
            ;; Packages are not read.
            (should (equal (typst-overlay--imports-hash
                            "#import \"@preview/physica:0.9.5\": *"
                            (typst-overlay--prelude-table))
                           "")))
          (set-buffer-modified-p nil))
      (delete-directory root t))))

(ert-deftest typst-overlay-test-batch-repeats ()
  "An equation written many times is compiled once and shown everywhere."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "$x$ and $y$, $x$ again, then $BAD$ and $x$, $BAD$."
      (typst-overlay-test--error-at "BAD" "unknown variable: BAD")
    ;; Editing one of them while compiling leaves the others shown.
    (goto-char (point-min))
    (search-forward "$x$ again")
    (replace-match "$z$ again" t t)
    (run-compiles)
    (should (equal (sort (copy-sequence compiled) #'string<) '("$BAD$" "$x$" "$y$")))
    (should (equal (typst-overlay-test--overlays 'typst-overlay) '("$x$" "$y$" "$x$")))
    (should (equal (typst-overlay-test--overlays 'typst-overlay-error) '("$BAD$" "$BAD$")))))

(ert-deftest typst-overlay-test-batch-after-teardown ()
  "Batches finishing after the mode is turned off change nothing."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches (typst-overlay-test--equations 3) #'ignore
    (typst-overlay-mode -1)
    (typst-overlay-mode 1)
    (run-compiles)
    (should (= typst-overlay--active-compiles 0))
    ;; Only the second enable's compiles placed overlays, once each.
    (should (= (length (typst-overlay-test--overlays 'typst-overlay)) 3))))

;;; Edits

;; Each case is (NAME TEXT STEPS COMPILED SHOWN).  TEXT is
;; rendered, then STEPS are applied, followed by a refresh and
;; running every compile.  A step is (insert POS STRING), (replace
;; FROM TO) for the first FROM, `undo' (the last insert or replace
;; is undone), `refresh', `force' (`typst-overlay-refresh' with a
;; prefix argument), `run', `run-newest-first' (compiles finish out
;; of order), `delete-images' (the cache folder's SVGs are
;; deleted), `reopen' (the mode is turned off and on), `remode'
;; (the major mode is set again, then the mode turned on, as its
;; hook would), (clone-insert STRING) (STRING is typed at the start
;; of an indirect clone of the buffer, as `org-capture' makes,
;; which is refreshed, compiled and killed) or (typst-version VERSION)
;; (typst says it is VERSION from now on).  COMPILED is
;; the equations compiled during STEPS, in order.  SHOWN describes
;; each equation's overlay in buffer order: its text when it shows
;; its own image, "TEXT showing OTHER" for another equation's
;; image, and "TEXT failed" when underlined as failed.

(defconst typst-overlay-test--edit-cases
  '(("nothing changed" "$a$ and $b$" () () ("$a$" "$b$"))
    ("text typed above: images reused"
     "$a$ and $b$" ((insert 1 "New. ")) () ("$a$" "$b$"))
    ("swapped: images reused"
     "$a$ and $b$" ((replace "$a$ and $b$" "$b$ and $a$")) () ("$b$" "$a$"))
    ("cut and pasted after the other: image reused"
     "$a$ and $bb$" ((replace "$a$ and $bb$" "$bb$ and $a$")) () ("$bb$" "$a$"))
    ("one edited: only it compiled"
     "$a$ and $b$" ((replace "$b$" "$c$")) ("$c$") ("$a$" "$c$"))
    ("one deleted"
     "$a$ and $b$" ((replace " and $b$" "")) () ("$a$"))
    ("duplicates, one deleted"
     "$x$ and $x$ and $y$" ((replace "$x$ and " "")) () ("$x$" "$y$"))
    ("duplicates, nothing changed"
     "$x$ and $x$" () () ("$x$" "$x$"))
    ("edited back: image reused from the cache"
     "$a$ and $b$" ((replace "$b$" "$c$") refresh run (replace "$c$" "$b$"))
     ("$c$") ("$a$" "$b$"))
    ("edited and restored before a refresh: image reused"
     "$a$ and $b$" ((replace "$b$" "$c$") (replace "$c$" "$b$")) () ("$a$" "$b$"))
    ("reopened: images loaded from the cache folder"
     "$a$ and $b$" (reopen) () ("$a$" "$b$"))
    ("major mode set again: overlays not doubled"
     "$a$ and $b$" (remode) () ("$a$" "$b$"))
    ("edited in an indirect clone: overlays not doubled, image shared"
     "$a$ and $b$" ((clone-insert "New $c$. ")) ("$c$") ("$c$" "$a$" "$b$"))
    ("edited in an indirect clone made while compiling: overlays not doubled"
     "$a$ and $b$" ((replace "$b$" "$c$") refresh (clone-insert "New. "))
     ("$c$" "$c$") ("$a$" "$c$"))
    ("images deleted from disk, then moved: overlays kept, nothing read"
     "$a$ and $b$" (delete-images (insert 1 "New. ")) () ("$a$" "$b$"))
    ("images deleted from disk, edited and restored: compiled again"
     "$a$ and $b$" (delete-images (replace "$b$" "$c$") (replace "$c$" "$b$"))
     ("$b$") ("$a$" "$b$"))
    ("failed and unchanged: not retried"
     "$a$ and $BAD$" () () ("$a$" "$BAD$ failed"))
    ("failed, then text typed above: not retried"
     "$a$ and $BAD$" ((insert 1 "New. ") refresh run (insert 1 "More. "))
     () ("$a$" "$BAD$ failed"))
    ("failed, moved, then fixed: its error is gone"
     "$a$ and $BAD$" ((insert 1 "New. ") refresh (replace "$BAD$" "$c$"))
     ("$c$") ("$a$" "$c$"))
    ("failed, cut and pasted before the other: retried"
     "$a$ and $BAD$" ((replace "$a$ and $BAD$" "$BAD$ and $a$"))
     ("$BAD$") ("$BAD$ failed" "$a$"))
    ("forced refresh: everything compiled again, failures too"
     "$a$ and $BAD$" (force) ("$a$" "$BAD$") ("$a$" "$BAD$ failed"))
    ("failed, edited and restored: retried"
     "$a$ and $BAD$" ((replace "$BAD$" "$BAX$") (replace "$BAX$" "$BAD$"))
     ("$BAD$") ("$a$" "$BAD$ failed"))
    ("moved while compiling: compiled once"
     "$a$ and $b$" ((replace "$b$" "$c$") refresh (insert 1 "New. "))
     ("$c$") ("$a$" "$c$"))
    ("moved at every refresh while compiling a failure: compiled once"
     "$a$ and $b$" ((replace "$b$" "$BAD$") refresh (insert 1 "New. ") refresh
                    (insert 1 "More. "))
     ("$BAD$") ("$a$" "$BAD$ failed"))
    ("edited and restored while compiling: compiled once"
     "$a$ and $b$" ((replace "$b$" "$c$") refresh (replace "c" "cc") (replace "cc" "c"))
     ("$c$") ("$a$" "$c$"))
    ("deleted while compiling: nothing shown"
     "$a$ and $b$" ((replace "$b$" "$c$") refresh (replace "$c$" ""))
     ("$c$") ("$a$"))
    ("deletion undone while compiling: compiled again and shown"
     "$a$ and $b$" ((replace "$b$" "$c$") refresh (replace "$c$" "") undo)
     ("$c$" "$c$") ("$a$" "$c$"))
    ("repeated, one inserted before them"
     "$x$ and $x$" ((insert 1 "$x$ and ")) () ("$x$" "$x$" "$x$"))
    ("repeated, one edited: others keep their image"
     "$x$ and $x$ or $x$" ((replace "$x$ or" "$y$ or")) ("$y$") ("$x$" "$y$" "$x$"))
    ("repeated failures, one deleted: the other not retried"
     "$BAD$ and $BAD$" ((replace "$BAD$ and " "")) () ("$BAD$ failed"))
    ("edit undone: image reused from the cache"
     "$a$ and $b$" ((replace "$b$" "$c$") refresh run undo) ("$c$") ("$a$" "$b$"))
    ("edit undone before a refresh: image reused"
     "$a$ and $b$" ((replace "$b$" "$c$") undo) () ("$a$" "$b$"))
    ("deletion undone: image reused from the cache"
     "$a$ and $b$" ((replace "$a$ and " "") refresh undo) () ("$a$" "$b$"))
    ("edited while compiling, results out of order: outdated one dropped"
     "$a$ and $b$" ((replace "$b$" "$c$") refresh (replace "$c$" "$d$") refresh
                    run-newest-first)
     ("$c$" "$d$") ("$a$" "$d$"))
    ("definition typed above, not used: nothing compiled"
     "#+begin_export typst\n#let k = 1\n#+end_export\n\n$a$ and $k$"
     ((replace "1\n" "1\n#let f(x) =\n") refresh run
      (replace "f(x) =" "f(x) = BAD"))
     () ("$a$" "$k$"))
    ("definition edited: only the equations using it compiled"
     "#+begin_export typst\n#let k = 1\n#+end_export\n\n$a$ and $k$"
     ((replace "k = 1" "k = 2")) ("$k$") ("$a$" "$k$"))
    ("edited while failing, results out of order: outdated failure dropped"
     "$a$ and $b$" ((replace "$b$" "$BAD$") refresh (replace "$BAD$" "$BAE$") refresh
                    run-newest-first)
     ("$BAD$" "$BAE$") ("$a$" "$BAE$"))
    ("typst upgraded: everything compiled again"
     "$a$ and $b$" ((typst-version "typst 0.16.0 (test)")) ("$a$" "$b$") ("$a$" "$b$"))
    ("typst upgraded, then reopened: everything compiled again"
     "$a$ and $b$" ((typst-version "typst 0.16.0 (test)") reopen)
     ("$a$" "$b$") ("$a$" "$b$")))
  "Edit cases: (NAME TEXT STEPS COMPILED SHOWN).")

(defun typst-overlay-test--shown ()
  "Describe each equation overlay in the buffer, in order.
See `typst-overlay-test--edit-cases'."
  (mapcar (lambda (overlay)
            (let ((text (buffer-substring-no-properties (overlay-start overlay)
                                                        (overlay-end overlay)))
                  (data (plist-get (cdr (overlay-get overlay 'typst-overlay-image))
                                   :data)))
              (cond
               ((overlay-get overlay 'typst-overlay-error) (concat text " failed"))
               ((string-match "<!-- \\(.*\\) -->" data)
                ;; An argument is compiled with a # before it.
                (if (member (match-string 1 data) (list text (concat "#" text)))
                    text
                  (format "%s showing %s" text (match-string 1 data)))))))
          (sort (seq-filter (lambda (overlay)
                              (or (overlay-get overlay 'typst-overlay)
                                  (overlay-get overlay 'typst-overlay-error)))
                            (overlays-in (point-min) (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(defun typst-overlay-test--run-edit-cases (cases)
  "Check every edit case in CASES."
  (dolist (case cases)
    (pcase-let ((`(,name ,text ,steps ,expected-compiled ,expected-shown) case)
                (typst-overlay-test--typst-version typst-overlay-test--typst-version))
      (typst-overlay-test--with-batches text
          (typst-overlay-test--error-at "BAD" "unknown variable: BAD")
        (run-compiles)
        (setq compiled nil)
        (buffer-enable-undo)
        (dolist (step (append steps '(refresh run)))
          (undo-boundary)
          (pcase step
            (`(insert ,pos ,string) (goto-char pos) (insert string))
            (`(replace ,from ,to)
             (goto-char (point-min))
             (search-forward from)
             (replace-match to t t))
            ('undo (primitive-undo 1 (if (car buffer-undo-list)
                                         buffer-undo-list
                                       (cdr buffer-undo-list))))
            ('refresh (typst-overlay-refresh))
            ('force (typst-overlay-refresh t))
            ('run (run-compiles))
            ('run-newest-first (run-compiles t))
            ('delete-images
             (dolist (file (directory-files-recursively dir "\\.svg\\'"))
               (delete-file file)))
            ('reopen (typst-overlay-mode -1) (typst-overlay-mode 1))
            ('remode (org-mode) (typst-overlay-mode 1))
            (`(clone-insert ,string)
             (let ((clone (make-indirect-buffer (current-buffer)
                                                (generate-new-buffer-name " *clone*")
                                                'clone)))
               (with-current-buffer clone
                 (goto-char (point-min))
                 (insert string)
                 (typst-overlay-refresh))
               (run-compiles)
               (kill-buffer clone)))
            (`(typst-version ,version) (setq typst-overlay-test--typst-version version))))
        (should (equal (list name expected-compiled expected-shown)
                       (list name compiled (typst-overlay-test--shown))))
        ;; Two on one equation could hide that another has none.
        (let ((starts (mapcar #'overlay-start
                              (append (typst-overlay-test--overlay-list 'typst-overlay)
                                      (typst-overlay-test--overlay-list
                                       'typst-overlay-error)))))
          (should (equal (list name (seq-uniq starts)) (list name starts))))))))

(ert-deftest typst-overlay-test-edits ()
  "After edits, only what changed is compiled and each equation shows its image."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--run-edit-cases typst-overlay-test--edit-cases))

(ert-deftest typst-overlay-test-moved-overlays-kept ()
  "Equations moved by typing before them keep their overlays."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "$a$ and $b$, $c$" #'ignore
    (run-compiles)
    (cl-flet ((overlays () (typst-overlay-test--overlay-list 'typst-overlay)))
      (let ((before (overlays))
            (reads 0))
        (cl-letf* ((read-svg (symbol-function 'typst-overlay--read-svg))
                   ((symbol-function 'typst-overlay--read-svg)
                    (lambda (path) (cl-incf reads) (funcall read-svg path))))
          (goto-char (point-min))
          (insert "New. ")
          (search-forward "$b$")
          (replace-match "$bb$" t t)
          (typst-overlay-refresh)
          (run-compiles))
        ;; $a$ and $c$ kept theirs; only $bb$ was read, once compiled.
        (should (= reads 1))
        (should (equal (typst-overlay-test--shown) '("$a$" "$bb$" "$c$")))
        (should (= (length (seq-intersection before (overlays))) 2))))))

;; Each case is (NAME EDIT KEPT): EDIT is (insert POS STRING) or
;; (delete BEG END), applied to "$x$ $x$ $x$".  KEPT says for each $x$
;; then in the buffer which overlay shows it: the index of the one it
;; had before, or nil for a new one.

(defconst typst-overlay-test--repeated-cases
  '(("nothing changed" nil (0 1 2))
    ("typed above" (insert 1 "New. ") (0 1 2))
    ("first deleted" (delete 1 5) (1 2))
    ("second deleted" (delete 5 9) (0 2))
    ("second edited" (insert 6 "y") (0 nil 2))
    ("another before them" (insert 1 "$x$ ") (nil 0 1 2))
    ("another between them" (insert 5 "$x$ ") (0 nil 1 2)))
  "Repeated equation cases: (NAME EDIT KEPT).")

(ert-deftest typst-overlay-test-repeated-overlays-kept ()
  "Repeated equations each keep their own overlay, rather than swap them."
  (skip-unless (treesit-language-available-p 'typst))
  (dolist (case typst-overlay-test--repeated-cases)
    (pcase-let ((`(,name ,edit ,expected) case))
      (typst-overlay-test--with-batches "$x$ $x$ $x$" #'ignore
        (run-compiles)
        (let ((before (typst-overlay-test--overlay-list 'typst-overlay)))
          (pcase edit
            (`(insert ,pos ,string) (goto-char pos) (insert string))
            (`(delete ,beg ,end) (delete-region beg end)))
          (typst-overlay-refresh)
          (run-compiles)
          (should (equal (list name expected)
                         (list name
                               (mapcar (lambda (overlay)
                                         (seq-position before overlay #'eq))
                                       (typst-overlay-test--overlay-list
                                        'typst-overlay))))))))))

;;; Unfinished text

;; An equation without its closing $ yet takes the opening $ of the next
;; one, so the text between the equations after it reads as math, and
;; they do not.  In Typst buffers, other unfinished text, such as a call
;; without its closing parenthesis, hides equations from the grammar too.

;; Each case is (NAME TEXT TYPED).  TYPED is typed at the @ in TEXT,
;; with a refresh after every key, as when typing pauses there.  The
;; equations of TEXT must keep their overlays all along, and nothing
;; else be shown but what is typed.

(defconst typst-overlay-test--typing-cases
  '(("in a paragraph" "In $a$ @ then $b$ and $c$.\n\nLater $d$." "$norm(x)^2$")
    ("in a list" "- In $a$.\n- @\n- Then $b$ and $c$.\n\nLater $d$." "$\"if\" x$")
    ("between paragraphs"
     "In $a$.\n\n@\n\nThen $b$ and $c$.\n\nLater $d$." "$ sum_(i=1)^n x_i $")
    ("before the others" "@ then $b$ and $c$." "$x_1$ or $y$")
    ("after the others" "In $a$ and $b$ @" "$x_1$ or $y$"))
  "Typing cases for both kinds of buffer: (NAME TEXT TYPED).")

(defconst typst-overlay-test--typst-typing-cases
  '(("equation under a heading"
     "= A\n\nIn $a$.\n\n@\n\nThen $b$.\n\n= B\n\nLater $c$." "The $norm(x)^2$ is")
    ("equation in a block"
     "In $a$.\n\n#block[\n  So $b$.\n\n  @\n\n  Then $c$.\n]\n\nLater $d$." "$norm(x)$")
    ("call" "= A\n\nIn $a$.\n\n@\n\nThen $b$.\n\n= B\n\nLater $c$."
     "#f([A], b: [B])")
    ("strong text" "= A\n\nIn $a$.\n\n@\n\nThen $b$.\n\n= B\n\nLater $c$."
     "Some *bold* text")
    ("emphasized text" "= A\n\nIn $a$.\n\n@\n\nThen $b$.\n\n= B\n\nLater $c$."
     "An _emph_ word")
    ("raw text" "In $a$.\n\n@\n\nThen $b$, `raw` and $c$." "Some `code` here"))
  "Typing cases for Typst buffers: (NAME TEXT TYPED).")

(defun typst-overlay-test--run-typing-cases (setup cases &optional before-text)
  "Check every typing case in CASES, preparing each buffer with SETUP.
BEFORE-TEXT, if non-nil, is inserted before each text.
A failure shows what had been typed when other equations changed."
  (let ((typst-overlay-test--setup setup))
    (pcase-dolist (`(,name ,text ,typed) cases)
      (typst-overlay-test--with-batches
          (concat before-text (string-replace "@" "" text)) #'ignore
        (run-compiles)
        (let ((beg (+ 1 (length before-text) (string-search "@" text)))
              (before (typst-overlay-test--overlay-list 'typst-overlay))
              changed)
          (dotimes (i (length typed))
            (goto-char (+ beg i))
            (insert (aref typed i))
            (typst-overlay-refresh)
            (run-compiles)
            (let ((shown (typst-overlay-test--overlay-list 'typst-overlay)))
              (unless (and (null (seq-difference before shown #'eq))
                           (seq-every-p (lambda (overlay)
                                          (<= beg (overlay-start overlay)
                                              (overlay-end overlay) (+ beg i 1)))
                                        (seq-difference shown before #'eq)))
                (push (substring typed 0 (1+ i)) changed))))
          (should (equal (list name nil) (list name (nreverse changed)))))))))

(ert-deftest typst-overlay-test-org-typing ()
  "In org buffers, typing an equation leaves the others alone."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--run-typing-cases #'typst-overlay-test--setup-org
                                        typst-overlay-test--typing-cases))

(ert-deftest typst-overlay-test-typst-typing ()
  "In Typst buffers, typing leaves the equations around it alone."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--run-typing-cases #'typst-overlay-test--setup-typst
                                        typst-overlay-test--typing-cases)
  (typst-overlay-test--run-typing-cases #'typst-overlay-test--setup-typst
                                        typst-overlay-test--typst-typing-cases))

;; Edit cases, as in `typst-overlay-test--edit-cases'.

(defconst typst-overlay-test--unfinished-cases
  '(("finished: only it is compiled"
     "$a$ X and $b$" ((replace "X" "$x") refresh run (replace "$x" "$x$"))
     ("$x$") ("$a$" "$x$" "$b$"))
    ("a failure after it: kept, not retried"
     "$a$ X and $BAD$" ((replace "X" "$x")) () ("$a$" "$BAD$ failed"))
    ("one after it compiling: shown when it is done"
     "$a$ X and $b$" ((replace "$b$" "$c$") refresh (replace "X" "$x"))
     ("$c$") ("$a$" "$c$"))
    ("one after it edited: compiled once it is finished"
     "$a$ X and $b$ or $c$" ((replace "X" "$x") refresh run (replace "$b$" "$d$")
                             (replace "$x" "$x$"))
     ("$x$" "$d$") ("$a$" "$x$" "$d$" "$c$"))
    ("one after it deleted: gone"
     "$a$ X and $b$ or $c$" ((replace "X" "$x") refresh run (replace "$b$" ""))
     () ("$a$" "$c$"))
    ("the closing $ of one deleted: only it is gone"
     "$a$ and $b$ or $c$" ((replace "$a$" "$a")) () ("$b$" "$c$"))
    ("opened unfinished, then finished: nothing misread is left"
     "$a$ and $x or $b$ so $c$" ((replace "$x" "$x$"))
     ("$x$" "$b$" "$c$") ("$a$" "$x$" "$b$" "$c$")))
  "Edit cases with unfinished text, for both kinds of buffer.")

(defconst typst-overlay-test--typst-unfinished-cases
  '(("unfinished definition: the others kept"
     "$a$\n\nX\n\n$b$ and $c$" ((replace "X" "#let f(x) = $x"))
     () ("$a$" "$b$" "$c$"))
    ("unfinished in two places, one finished: nothing misread is left"
     "$a$ and $x or $b$ so $c$.\n\n#f(" ((replace "$x" "$x$"))
     ("$x$" "$b$" "$c$") ("$a$" "$x$" "$b$" "$c$")))
  "Edit cases with unfinished text, for Typst buffers.")

(defconst typst-overlay-test--drawing-edit-cases
  '(("nothing changed"
     "$a$ and #diagram($x$)" () () ("$a$" "#diagram($x$)"))
    ("math in it edited: only it is compiled, whole"
     "$a$ and #diagram($x$)" ((replace "$x$" "$y$"))
     ("#diagram($y$)") ("$a$" "#diagram($y$)"))
    ("definition edited: only the drawing using it is compiled"
     "#let k = 1\n\n$a$ and #diagram($k$)" ((replace "k = 1" "k = 2"))
     ("#diagram($k$)") ("$a$" "#diagram($k$)"))
    ("as an argument, its caption edited: kept"
     "#figure(diagram($x$), caption: [$c$ one])" ((replace "one" "two"))
     () ("diagram($x$)" "$c$"))
    ("as an argument, edited: only it is compiled"
     "#figure(diagram($x$), caption: [$c$])" ((replace "$x$" "$y$"))
     ("#diagram($y$)") ("diagram($y$)" "$c$"))
    ("definition in its block edited: only it is compiled"
     "$a$ #box[#let k = 1\n#diagram($k$)]" ((replace "k = 1" "k = 2"))
     ("#diagram($k$)") ("$a$" "#diagram($k$)"))
    ("broken equation in it: it fails as a whole"
     "$a$ and #diagram($x$)" ((replace "$x$" "$BAD$"))
     ("#diagram($BAD$)") ("$a$" "#diagram($BAD$) failed"))
    ("call renamed: its math is drawn instead"
     "$a$ and #diagram($x$)" ((replace "#diagram" "#box"))
     ("$x$") ("$a$" "$x$"))
    ("closing parenthesis deleted: only it is gone"
     "$a$ and #diagram($x$)\n\n$b$" ((replace "$x$)" "$x$"))
     () ("$a$" "$b$"))
    ("text before it unfinished: kept"
     "$a$ X\n\n#diagram($x$) and $b$" ((replace "X" "#f("))
     () ("$a$" "#diagram($x$)" "$b$"))
    ("own function edited: only its drawing is compiled"
     "#let fig(r) = diagram(r, 1)\n$a$ and #fig($x$)" ((replace "r, 1" "r, 2"))
     ("#fig($x$)") ("$a$" "#fig($x$)"))
    ("own function no longer draws: its math is drawn instead"
     "#let fig(r) = diagram(r)\n$a$ and #fig($x$)" ((replace "= diagram" "= box"))
     ("$x$") ("$a$" "$x$"))
    ("name becoming a longer one: gone"
     "#let d = diagram($x$)\n$a$ and #d Z" ((replace " Z" "iagram( Z"))
     () ("$a$"))
    ("argument becoming a longer name: gone"
     "#let d = diagram($x$)\n$a$ and #figure(d) Z" ((replace ") Z" "ot( Z"))
     () ("$a$"))
    ;; Imports are in every prelude, so all is compiled again.
    ("import edited: its math is drawn instead"
     "$a$ and #diagram($x$)" ((replace ": diagram" ": node"))
     ("$a$" "$x$") ("$a$" "$x$"))
    ("import added: drawn whole"
     "$a$ and #canvas($x$)" ((replace "cetz:0.0.1\"" "cetz:0.0.1\": canvas"))
     ("$a$" "#canvas($x$)") ("$a$" "#canvas($x$)")))
  "Edit cases after `typst-overlay-test--drawing-imports'.")

(defconst typst-overlay-test--table-edit-cases
  '(("fails: what is in it is shown instead, with its own errors"
     "$a$ and #table($x$, [$y$], $BAD$)" ()
     () ("$a$" "$x$" "$y$" "$BAD$ failed"))
    ("fails outside its equations: no error"
     "$a$ and #figure(table([BAD], $x$), caption: [$c$])" ()
     () ("$a$" "$x$" "$c$"))
    ("fails, without equations: nothing shown"
     "#let t = table([BAD])\n$a$ and #t" () () ("$a$"))
    ("one in it is still drawn"
     "#table([BAD], table($x$), $y$)" () () ("table($x$)" "$y$"))
    ("fails, then mended: drawn"
     "$a$ and #table($x$, $BAD$)" ((replace "$BAD$" "$b$"))
     ("#table($x$, $b$)") ("$a$" "#table($x$, $b$)"))
    ("drawn, then broken: what is in it is shown"
     "$a$ and #table($x$, $b$)" ((replace "$b$" "$BAD$"))
     ("#table($x$, $BAD$)" "$x$" "$BAD$") ("$a$" "$x$" "$BAD$ failed"))
    ("fails, text around it edited: not compiled again"
     "$a$ and #table($x$, [BAD])" ((replace "and" "or")) () ("$a$" "$x$"))
    ("fails, all compiled again: tried again"
     "#table($x$, [BAD])" (force) ("#table($x$, [BAD])" "$x$") ("$x$"))
    ("syntax error in it"
     "#table($a$, $frac(1, 2 BAD$) and $b$" ()
     () ("$a$" "$frac(1, 2 BAD$ failed" "$b$")))
  "Edit cases for tables, as in `typst-overlay-test--edit-cases'.")

(ert-deftest typst-overlay-test-table-edits ()
  "A table that cannot be drawn is replaced by what is in it."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((typst-overlay-test--setup #'typst-overlay-test--setup-typst))
    (typst-overlay-test--run-edit-cases typst-overlay-test--table-edit-cases)))

(ert-deftest typst-overlay-test-table-too-large ()
  "A table Emacs cannot draw is replaced by what is in it, also from the cache."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((typst-overlay-test--setup #'typst-overlay-test--setup-typst))
    (typst-overlay-test--with-batches "$a$ and #table($x$)" #'ignore
      (cl-letf (((symbol-function 'typst-overlay--too-large-p) #'always))
        (run-compiles)
        (should (equal (typst-overlay-test--shown) '("$a$" "$x$")))
        (clrhash typst-overlay--undrawable)
        (typst-overlay-mode -1)
        (typst-overlay-mode 1)
        (should (equal (typst-overlay-test--shown) '("$a$" "$x$")))))))

(defconst typst-overlay-test--drawing-typing-cases
  '(("drawing" "= A\n\nIn $a$.\n\n@\n\nThen $b$ and #diagram($c$).\n\n= B\n\nLater $d$."
     "#diagram($ A -> B $, edge(\"->\"))")
    ("drawing over lines" "In $a$.\n\n@\n\nThen #diagram($b$) and $c$."
     "#cetz.canvas({\n  content((0, 0), $x$)\n})")
    ("drawing as an argument" "In $a$.\n\n@\n\nThen #diagram($b$) and $c$."
     "#figure(diagram($x$), caption: [$y$])")
    ("equation beside a drawing" "In #diagram($a$) @ then #diagram($b$)."
     "$norm(x)^2$"))
  "Typing cases after `typst-overlay-test--drawing-imports'.")

(ert-deftest typst-overlay-test-drawing-edits ()
  "Drawings are kept and compiled again as equations are."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((typst-overlay-test--setup #'typst-overlay-test--setup-typst))
    (typst-overlay-test--run-edit-cases
     (mapcar (pcase-lambda (`(,name ,text . ,rest))
               `(,name ,(concat typst-overlay-test--drawing-imports text) ,@rest))
             typst-overlay-test--drawing-edit-cases)))
  (typst-overlay-test--run-typing-cases #'typst-overlay-test--setup-typst
                                        typst-overlay-test--drawing-typing-cases
                                        typst-overlay-test--drawing-imports))

(ert-deftest typst-overlay-test-unfinished ()
  "Equations keep what they show while text before them is unfinished."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--run-edit-cases typst-overlay-test--unfinished-cases)
  (let ((typst-overlay-test--setup #'typst-overlay-test--setup-typst))
    (typst-overlay-test--run-edit-cases typst-overlay-test--unfinished-cases)
    (typst-overlay-test--run-edit-cases typst-overlay-test--typst-unfinished-cases)))

(ert-deftest typst-overlay-test-equation-face ()
  "Images are shown in their own face; hidden, the source keeps its own."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "Text $a$ end." #'ignore
    (run-compiles)
    (let ((overlay (car (typst-overlay-test--overlay-list 'typst-overlay))))
      (goto-char (point-max))
      (typst-overlay--post-command-update)
      (should (eq (overlay-get overlay 'face) 'typst-overlay-equation))
      (goto-char (point-min))
      (search-forward "$a")
      (typst-overlay--post-command-update)
      (should-not (overlay-get overlay 'display))
      (should-not (overlay-get overlay 'face))
      (goto-char (point-max))
      (typst-overlay--post-command-update)
      (should (eq (overlay-get overlay 'face) 'typst-overlay-equation)))))

(ert-deftest typst-overlay-test-upward-entry ()
  "Only moving up by lines into an equation puts point at its end."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "Text $abcdef$ end." #'ignore
    (run-compiles)
    (cl-flet ((enter (command)
                ;; From after the equation, onto its start.
                (goto-char (point-max))
                (typst-overlay--post-command-update)
                (search-backward "$abc")
                (let ((this-command command))
                  (typst-overlay--post-command-update))
                (current-column)))
      ;; On its closing $.
      (should (= (enter 'previous-line) 12))
      ;; Searching or clicking puts point where it meant to.
      (should (= (enter 'isearch-repeat-backward) 5))
      (should (= (enter 'mouse-set-point) 5)))))

(ert-deftest typst-overlay-test-no-typst-parser ()
  "Buffers without a Typst parser, or with another one first, get one."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "Text $a$ end." #'ignore
    (text-mode)
    (typst-overlay-mode 1)
    (run-compiles)
    (should (equal (typst-overlay-test--shown) '("$a$"))))
  ;; Since Emacs 31 an indirect clone does not share its base's parsers.
  (typst-overlay-test--with-batches "Text $a$ and $b$." #'ignore
    (text-mode)
    (typst-overlay-test--setup-typst)
    (typst-overlay-mode 1)
    (run-compiles)
    (let ((clone (make-indirect-buffer (current-buffer)
                                       (generate-new-buffer-name " *clone*")
                                       'clone)))
      (should (equal (with-current-buffer clone (typst-overlay-test--shown))
                     '("$a$" "$b$")))
      (kill-buffer clone)))
  ;; CI has no other grammar.
  (when (treesit-language-available-p 'json)
    (should (equal (typst-overlay-test--detect
                    (lambda () (treesit-parser-create 'json)) "Text $a$ end.")
                   '("$a$")))))

(ert-deftest typst-overlay-test-narrowed ()
  "Refreshing a narrowed buffer keeps the equations outside it."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "* A\n$a$\n* B\n$b$\n" #'ignore
    (run-compiles)
    (goto-char (point-min))
    (search-forward "* B")
    (narrow-to-region (point-min) (match-beginning 0))
    (typst-overlay-refresh)
    (run-compiles)
    (widen)
    (should (equal (typst-overlay-test--shown) '("$a$" "$b$")))))

(ert-deftest typst-overlay-test-finished-while-narrowed ()
  "Compiles finishing outside the narrowing are shown, as are their errors."
  (skip-unless (treesit-language-available-p 'typst))
  ;; One slot: the retry without $BAD$ needs the first batch's back.
  (let ((typst-overlay-max-active-compiles 1))
    (typst-overlay-test--with-batches "Text $a$ and $BAD$ and $b$."
        (typst-overlay-test--error-at "BAD" "unknown variable: BAD")
      (narrow-to-region 1 5)
      (run-compiles)
      (should (equal (list (point-min) (point-max)) '(1 5)))
      (widen)
      (should (equal (typst-overlay-test--shown) '("$a$" "$BAD$ failed" "$b$")))
      (should (= typst-overlay--active-compiles 0)))))

(ert-deftest typst-overlay-test-start-fails-while-narrowed ()
  "A compile that cannot start outside the narrowing shows why."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "Text and $a$." #'ignore
    (run-compiles)
    (goto-char (point-max))
    (insert " $c$")
    (narrow-to-region 1 5)
    (cl-letf (((symbol-function 'typst-overlay--compile-async)
               (lambda (&rest _) (signal 'file-missing '("No typst")))))
      (typst-overlay-refresh))
    (widen)
    (should (equal (typst-overlay-test--shown) '("$a$" "$c$ failed")))))

(defun typst-overlay-test--preview ()
  "Describe the preview: its placement and the equation in its image.
Placement is \"beside\" or \"below\", or the result is nil if there is
no preview."
  (let ((preview typst-overlay--preview))
    (when (and preview (overlay-buffer preview))
      (let* ((string (overlay-get preview 'after-string))
             (data (plist-get (cdr (get-text-property 1 'display string)) :data)))
        (string-match "<!-- \\(\\(?:.\\|\n\\)*\\) -->" data)
        (list (if (eq (aref string 0) ?\n) "below" "beside")
              (match-string 1 data))))))

(ert-deftest typst-overlay-test-preview ()
  "The equation point is in is shown beside it, and kept while edited."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "Text $a$ and\n$\nc\n$ end." #'ignore
    (run-compiles)
    (cl-flet ((move (string)
                (goto-char (point-min))
                (search-forward string)
                (typst-overlay--post-command-update)))
      (move "$a")
      (should (equal (typst-overlay-test--preview) '("beside" "$a$")))
      (should (eq (get-text-property 1 'face (overlay-get typst-overlay--preview
                                                           'after-string))
                  'typst-overlay-preview))
      ;; Its overlay is gone while it is edited; the old image stays.
      (insert "x")
      (typst-overlay--post-command-update)
      (should (equal (typst-overlay-test--preview) '("beside" "$a$")))
      ;; Rendered again, while point is still inside.
      (typst-overlay-refresh)
      (run-compiles)
      (typst-overlay--post-command-update)
      (should (equal (typst-overlay-test--preview) '("beside" "$ax$")))
      (move "\nc")
      (should (equal (typst-overlay-test--preview) '("below" "$\nc\n$")))
      (move " end")
      (should-not (typst-overlay-test--preview))
      (let ((typst-overlay-preview nil))
        (move "$a")
        (should-not (typst-overlay-test--preview)))
      ;; Turning the mode off removes it.
      (move "$a")
      (should (typst-overlay-test--preview))
      (typst-overlay-mode -1)
      (should-not (typst-overlay-test--preview))
      (typst-overlay-mode 1))))

(ert-deftest typst-overlay-test-compiling-ignored ()
  "While an equation compiles, its overlay is invisible to everything else."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "Text $a$ end." #'ignore
    (goto-char 7)
    (should (= (length (overlays-at (point))) 1))
    (let ((properties (overlay-properties (car (overlays-at (point))))))
      (typst-overlay--post-command-update)
      (should-not typst-overlay--active-overlay)
      (should-not (typst-overlay-test--preview))
      (typst-overlay--resize-images)
      (typst-overlay--eldoc (lambda (&rest _) (ert-fail "Documented")))
      (should-not (typst-overlay--error-overlays))
      (dolist (property '(display face help-echo))
        (should-not (plist-get properties property)))
      (should (equal (overlay-properties (car (overlays-at (point)))) properties)))
    ;; Point has been in it since before it was shown.
    (run-compiles)
    (should (equal (typst-overlay-test--preview) '("beside" "$a$")))))

;; "Text $a$$b$ end." starts $a$ at 6 and $b$ at 9, which ends at 12.
(defconst typst-overlay-test--drawn-at-point-cases
  '(("at the start" 6 "$a$")
    ("on the closing $" 8 "$a$")
    ("between the two: only the second" 9 "$b$")
    ("right after the last" 12 nil))
  "Cases of point while equations are drawn: (NAME POINT HIDDEN).")

(ert-deftest typst-overlay-test-drawn-at-point ()
  "An equation drawn with point inside it keeps showing its source."
  (skip-unless (treesit-language-available-p 'typst))
  (dolist (case typst-overlay-test--drawn-at-point-cases)
    (pcase-let ((`(,name ,pos ,hidden) case))
      (typst-overlay-test--with-batches "Text $a$$b$ end." #'ignore
        (goto-char pos)
        (run-compiles)
        (should (equal (typst-overlay-test--shown) '("$a$" "$b$")))
        (should (equal
                 (list name (and hidden (list hidden)) (and hidden (list "beside" hidden)))
                 (list name
                       (mapcar (lambda (overlay)
                                 (buffer-substring-no-properties
                                  (overlay-start overlay) (overlay-end overlay)))
                               (seq-remove (lambda (overlay) (overlay-get overlay 'display))
                                           (typst-overlay-test--overlay-list 'typst-overlay)))
                       (typst-overlay-test--preview))))))))

(ert-deftest typst-overlay-test-idle-refresh ()
  "Edits refresh the overlays once Emacs is idle, unless turned off."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((run-with-idle-timer (symbol-function 'run-with-idle-timer))
        timers)
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (secs repeat fn &rest args)
                 ;; Others, such as ElDoc, use idle timers too.
                 (if (not (eq fn #'typst-overlay--idle-refresh))
                     (apply run-with-idle-timer secs repeat fn args)
                   (push (list secs fn args) timers)
                   (timer-create)))))
      (typst-overlay-test--with-batches "$a$ and $b$" #'ignore
        (run-compiles)
        (setq compiled nil)
        ;; One refresh is scheduled for the edits typed until then.
        (goto-char (point-min))
        (search-forward "$b$")
        (replace-match "$c$" t t)
        (insert " more")
        (should (= (length timers) 1))
        (pcase-let ((`(,secs ,fn ,args) (car timers)))
          (should (= secs typst-overlay-idle-refresh-delay))
          (apply fn args))
        (run-compiles)
        (should (equal compiled '("$c$")))
        (should (equal (typst-overlay-test--shown) '("$a$" "$c$")))
        ;; Turning the mode off cancels a pending refresh.
        (insert "x")
        (should (= (length timers) 2))
        (typst-overlay-mode -1)
        (should-not typst-overlay--idle-timer)
        (should-not (memq #'typst-overlay--schedule-refresh after-change-functions))
        (typst-overlay-mode 1))
      (setq timers nil)
      (let ((typst-overlay-idle-refresh-delay nil))
        (typst-overlay-test--with-batches "$a$" #'ignore
          (insert "x")
          (should-not timers))))))

;; Each case is (NAME STEPS BASE CLONE).  STEPS are applied to a rendered
;; buffer with the text "$a$ and $b$", then the pending idle refreshes
;; and every compile run.  A step is `clone' (an indirect clone is
;; made), `kill' (the clone is killed) or (BUFFER . ACTION), with BUFFER
;; `base' or `clone' and ACTION (FROM TO), to replace FROM, or `off', to
;; turn the mode off.  BASE and CLONE are what the two buffers then show,
;; as in `typst-overlay-test--edit-cases'.

(defconst typst-overlay-test--shared-text-cases
  '(("edited in the clone"
     (clone (clone "$a$" "$c$") (clone "$b$" "$b$ $d$"))
     ("$c$" "$b$" "$d$") ("$c$" "$b$" "$d$"))
    ("edited in the original"
     (clone (base "$a$" "$c$") (base "$b$" "$b$ $d$"))
     ("$c$" "$b$" "$d$") ("$c$" "$b$" "$d$"))
    ("deleted in the clone"
     (clone (clone "$a$ and " "")) ("$b$") ("$b$"))
    ("cloned while a refresh is pending, then edited"
     ((base "$a$" "$c$") clone (base "$b$" "$d$")) ("$c$" "$d$") ("$c$" "$d$"))
    ("clone killed before the refresh"
     (clone (clone "$a$" "$c$") kill) ("$c$" "$b$") nil)
    ("original edited after the clone is killed"
     (clone kill (base "$a$" "$c$")) ("$c$" "$b$") nil)
    ("mode off in the clone: nothing shown there"
     (clone (clone . off) (base "$a$" "$c$")) ("$c$" "$b$") nil)
    ("mode turned off in the clone before the refresh"
     (clone (clone "$a$" "$c$") (clone . off)) ("$c$" "$b$") nil)
    ("mode off in the original: nothing shown there"
     (clone (base . off) (clone "$a$" "$c$")) nil ("$c$" "$b$")))
  "Cases of buffers sharing their text: (NAME STEPS BASE CLONE).")

(ert-deftest typst-overlay-test-shared-text ()
  "An edit refreshes every buffer that shares the text and has the mode on."
  (skip-unless (treesit-language-available-p 'typst))
  (dolist (case typst-overlay-test--shared-text-cases)
    (pcase-let ((`(,name ,steps ,expected-base ,expected-clone) case)
                (run-with-idle-timer (symbol-function 'run-with-idle-timer))
                (cancel-timer (symbol-function 'cancel-timer))
                (timers nil)
                (clone nil))
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (secs repeat fn &rest args)
                   ;; Others, such as ElDoc, use idle timers too.
                   (if (not (eq fn #'typst-overlay--idle-refresh))
                       (apply run-with-idle-timer secs repeat fn args)
                     (let ((timer (timer-create)))
                       (push (cons timer (lambda () (apply fn args))) timers)
                       timer))))
                ((symbol-function 'cancel-timer)
                 (lambda (timer)
                   (setq timers (assq-delete-all timer timers))
                   (funcall cancel-timer timer))))
        (typst-overlay-test--with-batches "$a$ and $b$" #'ignore
          (run-compiles)
          (unwind-protect
              (progn
                (dolist (step steps)
                  (pcase step
                    ('clone
                     (setq clone (make-indirect-buffer
                                  (current-buffer)
                                  (generate-new-buffer-name " *clone*") 'clone)))
                    ('kill (kill-buffer clone))
                    (`(,buffer . ,action)
                     (with-current-buffer (if (eq buffer 'clone) clone (current-buffer))
                       (pcase action
                         ('off (typst-overlay-mode -1))
                         (`(,from ,to)
                          (goto-char (point-min))
                          (search-forward from)
                          (replace-match to t t)))))))
                (while timers
                  (funcall (cdr (pop timers))))
                (run-compiles)
                (should (equal (list name expected-base expected-clone)
                               (list name
                                     (typst-overlay-test--shown)
                                     (when (buffer-live-p clone)
                                       (with-current-buffer clone
                                         (typst-overlay-test--shown)))))))
            (when (buffer-live-p clone)
              (kill-buffer clone))))))))

(ert-deftest typst-overlay-test-flymake ()
  "Failed equations are reported to Flymake, and still marked as failed."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((typst-overlay-use-flymake t))
    (typst-overlay-test--with-batches
        (replace-regexp-in-string "x_2" "BAD" (typst-overlay-test--equations 3))
        (typst-overlay-test--error-at "BAD" "unknown variable: BAD")
      (cl-flet ((diagnostics ()
                  (mapcar (lambda (diag)
                            (list (buffer-substring-no-properties
                                   (flymake-diagnostic-beg diag)
                                   (flymake-diagnostic-end diag))
                                  ;; Flymake 1.4 and later add the
                                  ;; origin to the text.
                                  (if (fboundp 'flymake-diagnostic-message)
                                      (flymake-diagnostic-message diag)
                                    (flymake-diagnostic-text diag))))
                          (flymake-diagnostics)))
                (error-face ()
                  (overlay-get (car (typst-overlay--error-overlays)) 'face)))
        (should (memq #'typst-overlay-flymake flymake-diagnostic-functions))
        ;; Newer Flymake only runs backends marked safe in untrusted buffers.
        (should (function-get 'typst-overlay-flymake 'flymake-always-safe))
        (flymake-mode 1)
        (flymake-start)
        ;; Errors from compiles finishing after the check are reported.
        (should-not (diagnostics))
        (run-compiles)
        (should (equal (diagnostics) '(("$BAD$" "unknown variable: BAD"))))
        (should (eq (error-face) 'typst-overlay-error))
        (flymake-mode -1)
        (flymake-mode 1)
        (flymake-start)
        (should (equal (diagnostics) '(("$BAD$" "unknown variable: BAD"))))
        ;; Turning the mode off clears its diagnostics.
        (typst-overlay-mode -1)
        (should-not (diagnostics))
        (should-not (memq #'typst-overlay-flymake flymake-diagnostic-functions))
        (flymake-mode -1)))))

(ert-deftest typst-overlay-test-flymake-opt-in ()
  "The backend is added where `typst-overlay-use-flymake' applies.
By default, in org buffers only."
  (skip-unless (treesit-language-available-p 'typst))
  (cl-flet ((added-p (setting mode)
              (let ((typst-overlay-use-flymake setting))
                (with-temp-buffer
                  (funcall mode)
                  (typst-overlay--add-flymake-backend)
                  (and (memq #'typst-overlay-flymake flymake-diagnostic-functions)
                       t)))))
    (should (eq (default-value 'typst-overlay-use-flymake) 'org))
    (should (added-p 'org #'org-mode))
    (should-not (added-p 'org #'fundamental-mode))
    (should (added-p t #'fundamental-mode))
    (should-not (added-p nil #'org-mode))))

(ert-deftest typst-overlay-test-flymake-eglot ()
  "With Eglot, the backend reports alongside its language server.
This holds whether Eglot starts before or after the mode."
  (skip-unless (treesit-language-available-p 'typst))
  (let ((typst-overlay-use-flymake t)
        (managed nil)
        saved)
    ;; Eglot says so while it manages the buffer, as 0.5.0 relied on.
    (cl-letf (((symbol-function 'eglot-managed-p) (lambda () managed)))
      (cl-flet ((eglot-on ()
                  ;; What Eglot does when it starts managing the buffer.
                  (setq managed t
                        saved flymake-diagnostic-functions)
                  (setq-local flymake-diagnostic-functions '(eglot-flymake-backend))
                  (run-hooks 'eglot-managed-mode-hook))
                (eglot-off ()
                  (setq managed nil)
                  (setq-local flymake-diagnostic-functions saved)
                  (run-hooks 'eglot-managed-mode-hook)))
        ;; Eglot starts after the mode.
        (typst-overlay-test--with-batches (typst-overlay-test--equations 1) #'ignore
          (should (equal flymake-diagnostic-functions '(typst-overlay-flymake t)))
          (eglot-on)
          (should (equal flymake-diagnostic-functions
                         '(typst-overlay-flymake eglot-flymake-backend)))
          (eglot-off)
          (should (equal flymake-diagnostic-functions '(typst-overlay-flymake t))))
        ;; Eglot starts before the mode.
        (typst-overlay-test--with-batches (typst-overlay-test--equations 1) #'ignore
          (typst-overlay-mode -1)
          (eglot-on)
          (typst-overlay-mode 1)
          (should (equal flymake-diagnostic-functions
                         '(typst-overlay-flymake eglot-flymake-backend)))
          (eglot-off)
          (should (memq #'typst-overlay-flymake flymake-diagnostic-functions))
          (typst-overlay-mode -1)
          (should-not (memq #'typst-overlay--add-flymake-backend
                            eglot-managed-mode-hook)))))))

(ert-deftest typst-overlay-test-cache-dir ()
  "Images are kept in a folder per file folder, in the cache directory."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "Text $x$." #'ignore
    (run-compiles)
    ;; Nothing is written next to the file.
    (should (equal (directory-files dir nil "\\`[^.]") '("cache")))
    (should (equal (sort (mapcar #'file-name-nondirectory
                                 (directory-files-recursively typst-overlay-cache-directory
                                                              "" t))
                         #'string<)
                   (list (typst-overlay--cache-dir-name (file-name-as-directory dir))
                         (concat (typst-overlay-element-cache-key
                                  (typst-overlay-record-element
                                   (car typst-overlay--records)))
                                 ".svg"))))
    ;; Buffers without a file, such as org-capture's, by their folder.
    (let ((default-directory (file-name-as-directory (expand-file-name "tmp" dir))))
      (make-directory default-directory)
      (typst-overlay-mode -1)
      (setq buffer-file-name nil)
      (typst-overlay-mode 1)
      (run-compiles)
      (should (equal (typst-overlay-test--shown) '("$x$")))
      (should (file-directory-p (typst-overlay--cache-dir)))
      (should (string-suffix-p "!tmp!" (typst-overlay--cache-dir))))))

(ert-deftest typst-overlay-test-cache-dir-name ()
  "Cache folders are named after their folder's path, as backup files are."
  (should (equal (typst-overlay--cache-dir-name "/home/me/notes/") "!home!me!notes!"))
  (should (equal (typst-overlay--cache-dir-name "/a!b/") "!a!!b!"))
  ;; Windows drives, as : is not allowed in file names there.
  (should (equal (typst-overlay--cache-dir-name "c:/Users/me/") "!drive_c!Users!me!"))
  ;; Too long a path is hashed.
  (let ((dir (concat "/" (make-string 120 ?a) "/")))
    (should (equal (typst-overlay--cache-dir-name dir)
                   (md5 (concat "!" (make-string 120 ?a) "!"))))))

(ert-deftest typst-overlay-test-prune-cache ()
  "Images not used for a while and leftover compile folders are deleted.
Nothing else is."
  (let* ((typst-overlay-cache-directory
          (file-name-as-directory (make-temp-file "typst-overlay-test-" t)))
         (typst-overlay-cache-max-age 30)
         (old (time-subtract nil (days-to-time 31)))
         (key (md5 "x")))
    (cl-flet ((make (path &optional time folder-time)
                (let ((file (expand-file-name path typst-overlay-cache-directory)))
                  (make-directory (file-name-directory file) t)
                  (write-region "" nil file)
                  (when time (set-file-times file time))
                  (when folder-time
                    (set-file-times (file-name-directory file) folder-time))))
              (exists (path)
                (file-exists-p (expand-file-name path typst-overlay-cache-directory))))
      (unwind-protect
          (progn
            (make (concat "!a!/" key ".svg") old)
            (make (concat "!b!/" key ".svg") old)
            (make (concat "!b!/" (md5 "y") ".svg"))
            (make "!c!/notes.svg" old)
            (make (concat "other/" key ".svg") old)
            ;; Compile folders, last changed so many hours ago.
            (let ((day-old (time-subtract nil (* 25 60 60)))
                  (recent (time-subtract nil (* 23 60 60))))
              (make "!left!/batch-aB3xY9/1.svg" nil day-old)
              (make "!used!/batch-aB3xY9/1.svg" old recent)
              (make "!used!/batch-notes/1.svg" old old)
              (make "!used!/batch-File00" old)
              (make "other/batch-aB3xY9/1.svg" old old))
            (make-directory (expand-file-name "!empty!" typst-overlay-cache-directory))
            (make-directory (expand-file-name "empty" typst-overlay-cache-directory))
            (typst-overlay--prune-cache)
            ;; Old images and the folders they leave empty are deleted.
            (should-not (exists "!a!"))
            (should-not (exists (concat "!b!/" key ".svg")))
            (should-not (exists "!empty!"))
            ;; So are compile folders that can no longer be in use.
            (should-not (exists "!left!"))
            (should (exists "!used!/batch-aB3xY9/1.svg"))
            ;; Recent images are kept, as is anything not named as the
            ;; cache names it.
            (should (exists (concat "!b!/" (md5 "y") ".svg")))
            (should (exists "!c!/notes.svg"))
            (should (exists (concat "other/" key ".svg")))
            (should (exists "!used!/batch-notes/1.svg"))
            (should (exists "!used!/batch-File00"))
            (should (exists "other/batch-aB3xY9/1.svg"))
            (should (exists "empty"))
            ;; Never, if turned off.
            (make (concat "!a!/" key ".svg") old)
            (let ((typst-overlay-cache-max-age nil))
              (typst-overlay--prune-cache))
            (should (exists (concat "!a!/" key ".svg"))))
        (delete-directory typst-overlay-cache-directory t)))))

(ert-deftest typst-overlay-test-clear-cache ()
  "Every cached image is deleted once confirmed, and nothing else is."
  (let* ((typst-overlay-cache-directory
          (file-name-as-directory (make-temp-file "typst-overlay-test-" t)))
         ;; Clearing is by hand, so it works with pruning turned off.
         (typst-overlay-cache-max-age nil)
         (image (concat (md5 "x") ".svg"))
         (day-old (time-subtract nil (* 25 60 60)))
         prompts answer)
    (cl-flet ((make (path)
                (let ((file (expand-file-name path typst-overlay-cache-directory)))
                  (make-directory (file-name-directory file) t)
                  (write-region (make-string 1024 ?x) nil file nil 'silent)))
              (exists (path)
                (file-exists-p (expand-file-name path typst-overlay-cache-directory))))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt) (push prompt prompts) answer)))
        (unwind-protect
            (progn
              ;; Nothing to delete, so nothing to ask.
              (typst-overlay-clear-cache)
              (should-not prompts)
              (make (concat "!a!/" image))
              (make (concat "!b!/" image))
              (make "!b!/notes.svg")
              (make (concat "other/" image))
              (make "!left!/batch-aB3xY9/1.svg")
              (set-file-times (expand-file-name "!left!/batch-aB3xY9"
                                                typst-overlay-cache-directory)
                              day-old)
              (make "!used!/batch-aB3xY9/1.svg")
              ;; Declined.
              (typst-overlay-clear-cache)
              (should (exists (concat "!a!/" image)))
              ;; The question says how much is deleted, and where.
              (should (string-match-p "\\b2 .*\\b2k" (car prompts)))
              (should (string-search (abbreviate-file-name
                                      typst-overlay-cache-directory)
                                     (car prompts)))
              (setq answer t)
              (typst-overlay-clear-cache)
              (should-not (exists "!a!"))
              (should-not (exists (concat "!b!/" image)))
              (should-not (exists "!left!"))
              ;; Not the cache's, or a compile still running.
              (should (exists "!b!/notes.svg"))
              (should (exists (concat "other/" image)))
              (should (exists "!used!/batch-aB3xY9/1.svg"))
              ;; A cache directory that does not exist is an empty cache.
              (setq prompts nil)
              (let ((typst-overlay-cache-directory
                     (expand-file-name "none/" typst-overlay-cache-directory)))
                (typst-overlay-clear-cache))
              (should-not prompts))
          (delete-directory typst-overlay-cache-directory t))))))

(ert-deftest typst-overlay-test-clear-cache-while-shown ()
  "Clearing the cache keeps the images shown, and compiles in progress."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "Text $x$." #'ignore
    (cl-letf (((symbol-function 'y-or-n-p) #'always))
      (run-compiles)
      (goto-char (point-max))
      (insert " And $y$.")
      (typst-overlay-refresh)
      ;; While $y$ is compiled.
      (typst-overlay-clear-cache)
      (should (equal (typst-overlay-test--shown) '("$x$")))
      (run-compiles)
      (should (equal (typst-overlay-test--shown) '("$x$" "$y$")))
      ;; Images shown need nothing, others are compiled again.
      (typst-overlay-clear-cache)
      (setq compiled nil)
      (typst-overlay-refresh)
      (run-compiles)
      (should-not compiled)
      (goto-char (point-max))
      (insert " Again $x$.")
      (typst-overlay-refresh)
      (run-compiles)
      (should (equal compiled '("$x$")))
      (should (equal (typst-overlay-test--shown) '("$x$" "$y$" "$x$"))))))

(ert-deftest typst-overlay-test-mark-used ()
  "Showing a cached image marks it used, so it is not pruned."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "Text $x$." #'ignore
    (run-compiles)
    (let ((file (car (directory-files-recursively typst-overlay-cache-directory
                                                  "\\.svg\\'")))
          (old (time-subtract nil (days-to-time 31))))
      (set-file-times file old)
      (clrhash typst-overlay--used-images)
      (typst-overlay-mode -1)
      (typst-overlay-mode 1)
      (should (time-less-p old (file-attribute-modification-time
                                (file-attributes file))))
      (typst-overlay--prune-cache)
      (should (file-exists-p file)))))

(ert-deftest typst-overlay-test-schedule-prune ()
  "The cache is pruned at most once a day, when Emacs is idle."
  (let ((typst-overlay--last-prune nil)
        (typst-overlay-cache-max-age 30)
        timers)
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (_secs _repeat fn &rest _) (push fn timers))))
      (typst-overlay--schedule-prune)
      (typst-overlay--schedule-prune)
      (should (equal timers '(typst-overlay--prune-cache)))
      (setq typst-overlay--last-prune (time-subtract nil (days-to-time 2)))
      (typst-overlay--schedule-prune)
      (should (= (length timers) 2))
      (let ((typst-overlay-cache-max-age nil)
            (typst-overlay--last-prune nil))
        (typst-overlay--schedule-prune)
        (should (= (length timers) 2))))))

(ert-deftest typst-overlay-test-version ()
  "The version is that of the Version header."
  (require 'lisp-mnt)
  (let ((header (lm-version (locate-library "typst-overlay.el"))))
    (should (string-match-p "\\`[0-9]+\\.[0-9]+\\.[0-9]+\\'" header))
    (should (equal typst-overlay-version header))
    (should (equal (typst-overlay-version) header))))

(ert-deftest typst-overlay-test-safe-extra-prelude ()
  "A string is safe as `typst-overlay-extra-prelude' in .dir-locals.el.
Also before the package is loaded, so the autoloads must say so."
  (let* ((dir (make-temp-file "typst-overlay-test-" t))
         (autoloads (expand-file-name "autoloads.el" dir))
         (check (lambda ()
                  (list (safe-local-variable-p 'typst-overlay-extra-prelude "#let k = 1")
                        (safe-local-variable-p 'typst-overlay-extra-prelude '(k))))))
    (unwind-protect
        (progn
          (should (equal (funcall check) '(t nil)))
          (copy-file (locate-library "typst-overlay.el") (file-name-as-directory dir))
          (let ((inhibit-message t))
            (loaddefs-generate dir autoloads))
          (cl-letf (((get 'typst-overlay-extra-prelude 'safe-local-variable) nil))
            (load autoloads nil t)
            (should (equal (funcall check) '(t nil)))))
      (delete-directory dir t))))

(ert-deftest typst-overlay-test-eldoc-org ()
  "ElDoc is turned on in org buffers, which have no ElDoc function."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "Text $x$." #'ignore
    (should eldoc-mode)
    (should (memq #'typst-overlay--eldoc eldoc-documentation-functions))
    (typst-overlay-mode -1)
    (should-not (memq #'typst-overlay--eldoc eldoc-documentation-functions))))

(ert-deftest typst-overlay-test-read-svg ()
  "Black is drawn in the text color; other colors are kept."
  (let ((file (make-temp-file "typst-overlay-test-" nil ".svg"
                              "<path fill=\"#000000\" stroke=\"#000000\"/><path fill=\"#ff0000\"/>")))
    (unwind-protect
        (should (equal (typst-overlay--read-svg file)
                       "<path fill=\"currentColor\" stroke=\"currentColor\"/><path fill=\"#ff0000\"/>"))
      (delete-file file))))

;;; Fonts

(defconst typst-overlay-test--font-args-cases
  '(("default: system fonts skipped" nil nil ("--ignore-system-fonts"))
    ("system fonts" t nil ())
    ("font folders" nil ("/a" "/b")
     ("--ignore-system-fonts" "--font-path" "/a" "--font-path" "/b")))
  "Font argument cases: (NAME SYSTEM-FONTS FONT-PATHS EXPECTED).")

(ert-deftest typst-overlay-test-font-args ()
  "Typst skips the system's fonts unless asked, and searches the font folders."
  (dolist (case typst-overlay-test--font-args-cases)
    (pcase-let ((`(,name ,system-fonts ,font-paths ,expected) case))
      (let ((typst-overlay-system-fonts system-fonts)
            (typst-overlay-font-paths font-paths))
        (should (equal (list name expected)
                       (list name (typst-overlay--font-args))))))))

(ert-deftest typst-overlay-test-font-cache-key ()
  "Font options change the cache key, but the defaults add nothing to it."
  (cl-letf* (((symbol-function 'typst-overlay--typst-version)
              (lambda () "typst 0.15.1 (test)"))
             (typst-overlay-extra-prelude "")
             (key (lambda () (typst-overlay-element-cache-key
                              (typst-overlay-test--element 1 "$x$"))))
             (default (funcall key)))
    (should (equal default (md5 (concat (md5 "$x$") (md5 "") (md5 "")
                                        typst-overlay--render-version
                                        "typst 0.15.1 (test)"))))
    (let ((typst-overlay-system-fonts t))
      (should-not (equal (funcall key) default)))
    (let ((typst-overlay-font-paths '("/fonts")))
      (should-not (equal (funcall key) default)))))

(ert-deftest typst-overlay-test-unknown-font-warning ()
  "A font typst could not find is warned about once, unless system fonts are on."
  (let ((output (concat "<stdin>:4:16: warning: unknown font family: fira math\n"
                        "<stdin>:9:16: warning: unknown font family: fira math\n"))
        warnings)
    (cl-letf (((symbol-function 'display-warning)
               (lambda (_type message &rest _) (push message warnings))))
      (let ((typst-overlay--warned-fonts nil))
        (let ((typst-overlay-system-fonts t))
          (typst-overlay--warn-unknown-fonts output))
        (should-not warnings)
        (typst-overlay--warn-unknown-fonts output)
        (typst-overlay--warn-unknown-fonts output)
        (should (= (length warnings) 1))
        (should (string-search "\"fira math\"" (car warnings)))))))

;;; Image size

(defconst typst-overlay-test--image-size-cases
  '(("real typst header, default scale"
     "<svg viewBox=\"0 0 13.2893 11.2268\" width=\"13.2893pt\" height=\"11.2268pt\" xmlns=\"http://www.w3.org/2000/svg\"><g/></svg>"
     1.3 (:height (1.3268 . em)))
    ("height on an inner element is ignored"
     "<svg width=\"30pt\"><rect height=\"22pt\"/></svg>" 1.3 (:scale 1.3))
    ("height without units falls back"
     "<svg width=\"30\" height=\"11\"><g/></svg>" 1.3 (:scale 1.3)))
  "Image size cases: (NAME SVG SCALE EXPECTED).
EXPECTED is the size property the image is created with.")

(ert-deftest typst-overlay-test-image-size ()
  "Images are sized in ems from the SVG height, or fall back to a scale."
  (dolist (case typst-overlay-test--image-size-cases)
    (pcase-let ((`(,name ,svg ,scale ,expected) case))
      (cl-letf (((symbol-function 'create-image)
                 (lambda (_data _type _data-p &rest props) props)))
        (let* ((typst-overlay-scale scale)
               (props (typst-overlay--create-image svg))
               (actual (if (plist-member props :height)
                           (let ((height (plist-get props :height)))
                             (list :height (cons (/ (round (* 10000 (car height))) 10000.0)
                                                 (cdr height))))
                         (list :scale (plist-get props :scale)))))
          (should (equal (list name expected) (list name actual))))))))

(ert-deftest typst-overlay-test-rescale ()
  "Changing the scale resizes the equations shown and the preview.
Also those outside a narrowing."
  (skip-unless (treesit-language-available-p 'typst))
  (typst-overlay-test--with-batches "Text $a$ and $b$." #'ignore
    ;; Unlike the stub the batches use, keep the scale.
    (cl-letf (((symbol-function 'create-image)
               (lambda (data _type _data-p &rest props)
                 (append (list 'image :type 'svg :data data) props))))
      (let ((typst-overlay-scale 1.0))
        (run-compiles)
        ;; Point in $b$: hidden, with its preview.
        (goto-char (point-min))
        (search-forward "$b")
        (typst-overlay--post-command-update)
        ;; Narrowed to $b$.
        (narrow-to-region (- (point) 2) (point-max))
        (setq typst-overlay-scale 2.0)
        ;; As once Emacs is idle.
        (while typst-overlay--resize-timer
          (accept-process-output nil 0.01))
        (widen)
        (cl-flet ((scale (image) (plist-get (cdr image) :scale)))
          (dolist (overlay (typst-overlay-test--overlay-list 'typst-overlay))
            (should (equal (scale (overlay-get overlay 'typst-overlay-image)) 2.0))
            (when (overlay-get overlay 'display)
              (should (equal (scale (overlay-get overlay 'display)) 2.0))))
          (should-not (overlay-get (typst-overlay--overlay-at-point) 'display))
          (should (equal (scale (get-text-property
                                 1 'display (overlay-get typst-overlay--preview
                                                         'after-string)))
                         2.0))
          ;; Its source still shown, and its image kept for when it is left.
          (should (equal (typst-overlay-test--shown) '("$a$" "$b$"))))))))

;;; Baseline

(defconst typst-overlay-test--ascent-cases
  '(("no descender: almost all above the baseline"
     "<a href=\"typst-overlay-depth:0.121\"/>" 6.983 84)
    ("descender" "<a href=\"typst-overlay-depth:2.255\"/>" 9.117 64)
    ("rounding error below zero" "<a href=\"typst-overlay-depth:-1e-16\"/>" 7.0 86)
    ("display equation: no depth" "<g/>" 24.11 center)
    ("depth deeper than the image is clamped"
     "<a href=\"typst-overlay-depth:50\"/>" 10.0 0))
  "Ascent cases: (NAME SVG HEIGHT EXPECTED).
HEIGHT is the image's height in points, including its 1pt margins.")

(ert-deftest typst-overlay-test-image-ascent ()
  "Inline equations sit on the baseline; others are centered."
  (dolist (case typst-overlay-test--ascent-cases)
    (pcase-let ((`(,name ,svg ,height ,expected) case))
      (should (equal (list name expected)
                     (list name (typst-overlay--image-ascent svg height)))))))

;;; End to end

;; Unlike the other tests, these run the real typst, to notice when its
;; SVG output or its diagnostics are no longer what the code expects.

(defconst typst-overlay-test--end-to-end-cases
  '(("inline and display"
     "Text $x$ and $ y $."
     (2)
     (("$x$" . inline) ("$ y $" . display)))
    ("broken equation: fails alone, the rest is compiled again"
     "Text $a$, $nope$ and $b$."
     (3 2)
     (("$a$" . inline) ("$nope$" . "unknown variable: nope") ("$b$" . inline)))
    ("syntax error: the innermost error is shown"
     "Text $a$, $\"oops$ and $b$."
     (3 2)
     (("$a$" . inline) ("$\"oops$" . "unclosed string") ("$b$" . inline)))
    ("broken prelude: fails the equations using it, all at once"
     "#+begin_export typst\n#let v = nope\n#+end_export\n\nText $a$, $v$ and $v^2$."
     (3 1)
     (("$a$" . inline)
      ("$v$" . "unknown variable: nope")
      ("$v^2$" . "unknown variable: nope"))))
  "End-to-end cases: (NAME TEXT BATCHES SHOWN).
BATCHES lists the page counts of the compiles, with one allowed at a
time.  An error that is not traced to its equations shows there: each
equation is then compiled on its own, with the same result.
SHOWN pairs each equation with what `typst-overlay-test--rendered'
returns for it.")

;; With a stand-in for Fletcher, so no package is downloaded.
(defconst typst-overlay-test--typst-end-to-end-cases
  '(("drawing: centered, with the math in it"
     "#import \"@preview/fletcher:0.0.1\": diagram\n
Text $x$ and #diagram($ A -> B $)."
     (2)
     (("$x$" . inline) ("#diagram($ A -> B $)" . display)))
    ("drawing as an argument"
     "#import \"@preview/fletcher:0.0.1\": diagram\n
#figure(diagram($ A -> B $), caption: [From $A$])"
     (2)
     (("diagram($ A -> B $)" . display) ("$A$" . inline)))
    ("own names"
     "#import \"@preview/fletcher:0.0.1\": diagram\n
#let fig(x) = diagram($#x -> B$)\n#let d = fig($C$)\n
#fig($A$) and #figure(d)"
     (2)
     (("#fig($A$)" . display) ("d" . display)))
    ("broken equation in a drawing: it fails alone"
     "#import \"@preview/fletcher:0.0.1\": diagram\n
Text $x$ and #diagram($nope$)."
     (2 1)
     (("$x$" . inline) ("#diagram($nope$)" . "unknown variable: nope")))
    ("table, with references and an image"
     "#table(columns: 1fr, [@a], image(\"a.svg\"), $x$)"
     (1)
     (("#table(columns: 1fr, [@a], image(\"a.svg\"), $x$)" . display)))
    ("table that needs the rest of the document"
     "#table($x$, context query(<a>).first(), $nope$)"
     (1 2 1)
     (("$x$" . inline) ("$nope$" . "unknown variable: nope"))))
  "End-to-end cases for Typst buffers.
As in `typst-overlay-test--end-to-end-cases'.")

(defun typst-overlay-test--rendered (overlay)
  "Describe what the equation OVERLAY shows.
That is its error message, or `inline' or `display' for an image with
everything the code reads from typst's SVG: black to replace, a height
in points and, if inline, a depth.  Otherwise it is the image."
  (or (overlay-get overlay 'typst-overlay-error)
      (let* ((image (overlay-get overlay 'typst-overlay-image))
             (props (cdr image))
             (ascent (plist-get props :ascent)))
        (cond
         ((not (and (string-search "currentColor" (plist-get props :data))
                    (plist-get props :height)))
          image)
         ((integerp ascent) 'inline)
         ((eq ascent 'center) 'display)
         (t image)))))

(defun typst-overlay-test--wait-for-compiles ()
  "Wait until the current buffer has no compiles left, or fail."
  (let ((deadline (time-add nil 60)))
    (while (or typst-overlay--compile-queue
               (> typst-overlay--active-compiles 0))
      (when (time-less-p deadline nil)
        (ert-fail "Timed out waiting for typst"))
      (accept-process-output nil 0.05))))

(defun typst-overlay-test--run-end-to-end-cases (setup cases)
  "Check every end-to-end case in CASES, preparing each buffer with SETUP."
  (dolist (case cases)
    (pcase-let* ((`(,name ,text ,expected-batches ,expected-shown) case)
                 (dir (make-temp-file "typst-overlay-test-" t))
                 (typst-overlay-cache-directory (expand-file-name "cache/" dir))
                 (typst-overlay-max-active-compiles 1)
                 (typst-overlay-extra-prelude "")
                 (project-vc-extra-root-markers '(".typst-overlay-test-root"))
                 (batches nil)
                 (compile-async (symbol-function 'typst-overlay--compile-async)))
      (unwind-protect
          (cl-letf (((symbol-function 'typst-overlay--compile-async)
                     (lambda (source &rest args)
                       (push (typst-overlay-test--page-count source) batches)
                       (apply compile-async source args)))
                    ;; CI's Emacs may lack SVG support; no real image is needed.
                    ((symbol-function 'image-type-available-p)
                     (lambda (&rest _) t))
                    ((symbol-function 'create-image)
                     (lambda (data _type _data-p &rest props)
                       (append (list 'image :type 'svg :data data) props))))
            ;; In a folder of a project, next to an image.
            (make-directory (expand-file-name "sub/" dir))
            (write-region "" nil (expand-file-name ".typst-overlay-test-root" dir))
            (write-region "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"9\" height=\"9\"/>"
                          nil (expand-file-name "sub/a.svg" dir))
            (with-temp-buffer
              (setq buffer-file-name (expand-file-name "sub/test.org" dir))
              (insert text)
              (funcall setup)
              (typst-overlay-mode 1)
              (typst-overlay-test--wait-for-compiles)
              (should (equal
                       (list name expected-batches expected-shown)
                       (list name (nreverse batches)
                             (mapcar
                              (lambda (overlay)
                                (cons (buffer-substring-no-properties
                                       (overlay-start overlay) (overlay-end overlay))
                                      (typst-overlay-test--rendered overlay)))
                              (sort (append
                                     (typst-overlay-test--overlay-list 'typst-overlay)
                                     (typst-overlay-test--overlay-list 'typst-overlay-error))
                                    (lambda (a b)
                                      (< (overlay-start a) (overlay-start b))))))))
              (set-buffer-modified-p nil)))
        (delete-directory dir t)))))

(ert-deftest typst-overlay-test-end-to-end ()
  "The real typst's images and errors are understood."
  (skip-unless (treesit-language-available-p 'typst))
  (skip-unless (executable-find "typst"))
  (typst-overlay-test--run-end-to-end-cases #'typst-overlay-test--setup-org
                                            typst-overlay-test--end-to-end-cases)
  (let* ((packages (make-temp-file "typst-overlay-test-" t))
         (package (expand-file-name "preview/fletcher/0.0.1/" packages))
         (process-environment (cons (concat "TYPST_PACKAGE_PATH=" packages)
                                    process-environment)))
    (unwind-protect
        (progn
          (make-directory package t)
          (write-region "[package]\nname = \"fletcher\"\nversion = \"0.0.1\"\nentrypoint = \"lib.typ\"\n"
                        nil (expand-file-name "typst.toml" package))
          (write-region "#let diagram(body) = box(stroke: 1pt, inset: 4pt, body)\n"
                        nil (expand-file-name "lib.typ" package))
          (typst-overlay-test--run-end-to-end-cases
           #'typst-overlay-test--setup-typst
           typst-overlay-test--typst-end-to-end-cases))
      (delete-directory packages t))))

;; Each pair is drawn the same.  Compared with each other, as images
;; differ between versions of typst.

(defconst typst-overlay-test--table-image-cases
  '(("shares of the page's width fit the content"
     "#table(columns: (1fr, 2fr), rows: 1fr, gutter: 1fr, [a], [bc])"
     "#table(columns: (auto, auto), rows: (auto,), gutter: auto, [a], [bc])")
    ("so do percentages, and nested ones"
     "#table(columns: (25%, 75%), rows: 50%, [a], table(columns: (10%, 1fr), [b], [c]))"
     "#table(columns: 2, [a], table(columns: 2, [b], [c]))")
    ("lengths are kept"
     "#table(columns: (2cm, 1fr), rows: 1cm, [a], [b])"
     "#table(columns: (auto, auto), rows: auto, block(width: 2cm - 10pt, height: 1cm - 10pt)[a], [b])")
    ("a wide table is wrapped, and the page is as wide"
     "#table(block(width: 100%, lorem(60)))"
     "#table(columns: 16cm, lorem(60))")
    ("a fill is never the color of the text"
     "#table(columns: 2, fill: (x, y) => if x == 0 { black }, table.header(table.cell(fill: black)[a], [b]), [c], table.cell(fill: black)[d])"
     "#table(columns: 2, fill: (luma(1), none), table.header([a], table.cell(fill: none)[b]), [c], table.cell(fill: luma(1))[d])")
    ("names the document takes"
     "#let (pad, counter, layout, measure, block) = (1, 1, 1, 1, 1)\n#table([a])"
     "#table([a])")
    ("references are drawn as written"
     "#table([@a @b[p. 1]], cite(<c>), link(<d>)[e])"
     "#table([\\@#str(\"a\") \\@#str(\"b\")], [\\@#str(\"c\")], [e])")
    ("text on a light fill is dark"
     "#table(columns: 3, table.cell(fill: yellow)[a], table.cell(fill: blue)[b], [c])"
     "#table(columns: 3, table.cell(fill: yellow, text(luma(1))[a]), table.cell(fill: blue)[b], [c])"))
  "Cases of how tables are drawn: (NAME TABLE SAME-AS).")

(ert-deftest typst-overlay-test-table-images ()
  "The real typst draws tables without a page or the rest of the document."
  (skip-unless (executable-find "typst"))
  (pcase-dolist (`(,name ,table ,same) typst-overlay-test--table-image-cases)
    (cl-flet ((draw (text)
                (with-temp-buffer
                  (insert typst-overlay--source-header
                          (typst-overlay--job-block
                           (typst-overlay-test--element 1 text)
                           ;; As in a dark theme.
                           "#set text(fill: white)\n"))
                  (let* ((coding-system-for-read 'binary)
                         (status (call-process-region
                                 nil nil "typst" t t nil
                                 "compile" "--format" "png" "-" "-")))
                    (list status (buffer-string))))))
      (let ((image (draw table)))
        (should (equal (list name 0) (list name (car image))))
        (should (string-search "PNG" (cadr image)))
        (should (equal (list name t) (list name (equal image (draw same)))))))))

(provide 'typst-overlay-test)

;;; typst-overlay-test.el ends here
