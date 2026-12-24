;;; use-package-keymap-tests.el --- Tests for use-package-keymap -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bingshan Chang <chang@bingshan.org>

;; This file is not part of GNU Emacs.

;; This file is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published
;; by the Free Software Foundation, either version 3 of the License,
;; or (at your option) any later version.

;; This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; ERT test suite for `use-package-keymap'.
;; Run the batch test command from the repository root with `lisp/'
;; and `test/' on `load-path'.

;;; Code:

(require 'bytecomp)
(require 'cl-lib)
(require 'ert)
(require 'package)
(require 'use-package-keymap)

;;;; Test helpers

(defun use-package-keymap-test--expand (form &optional minimal)
  "Macroexpand `use-package' FORM with optional MINIMAL flag."
  (let ((use-package-expand-minimally minimal)
        (byte-compile-current-file nil))
    (macroexpand-1 form)))

(defun use-package-keymap-test--flatten (tree)
  "Return a flat list of all subforms and atoms inside TREE."
  (cond
   ((null tree) nil)
   ((consp tree)
    (cons tree
          (append (use-package-keymap-test--flatten (car tree))
                  (use-package-keymap-test--flatten (cdr tree)))))
   (t (list tree))))

(defun use-package-keymap-test--find-forms (tree head)
  "Return all sublists in TREE whose `car' is `eq' to HEAD."
  (cl-remove-if-not
   (lambda (node) (and (consp node) (eq (car node) head)))
   (use-package-keymap-test--flatten tree)))

(defmacro use-package-keymap-test--with-override-map (&rest body)
  "Run BODY with an isolated `use-package-keymap-override-map'."
  (declare (indent 0) (debug t))
  `(let* ((use-package-keymap-override-map (make-sparse-keymap))
          (use-package-keymap--override-alist
           (list (cons t use-package-keymap-override-map))))
     ,@body))

(defmacro use-package-keymap-test--with-global-map (&rest body)
  "Run BODY with an isolated copy of the current global keymap."
  (declare (indent 0) (debug t))
  `(let ((saved-global (current-global-map))
         (temp-global (make-sparse-keymap)))
     (unwind-protect
         (progn
           (use-global-map temp-global)
           ,@body)
       (use-global-map saved-global))))

(defun use-package-keymap-test--cleanup-symbol (sym)
  "Remove variable value, function definition, and plist from SYM."
  (makunbound sym)
  (fmakunbound sym)
  (setplist sym nil))

;;;; 1. Registration and zero `bind-key' dependency

(ert-deftest use-package-keymap-test-registration-and-zero-bind-key ()
  "Verify zero `bind-key' dependency and keyword registration."
  (should-not (featurep 'bind-key))
  (should (memq :keymap use-package-deferring-keywords))
  (should (memq :keymap* use-package-deferring-keywords))
  (let ((idx-after (cl-position :after use-package-keywords))
        (idx-keymap (cl-position :keymap use-package-keywords))
        (idx-star (cl-position :keymap* use-package-keywords))
        (idx-bind (cl-position :bind use-package-keywords))
        (idx-init (cl-position :init use-package-keywords))
        (idx-config (cl-position :config use-package-keywords)))
    (should idx-keymap)
    (should idx-star)
    (should (< idx-after idx-keymap idx-star idx-bind))
    (should (< idx-star idx-init idx-config)))
  (should (keymapp use-package-keymap-override-map))
  (should (eq (cdr (assq t use-package-keymap--override-alist))
              use-package-keymap-override-map))
  (should (memq 'use-package-keymap--override-alist
                emulation-mode-map-alists)))

;;;; 2. Compile-time key normalization (valid keys)

(ert-deftest use-package-keymap-test-key-normalization-valid ()
  "Verify string, remap, and event-vector normalization."
  (let* ((args (use-package-normalize/:keymap
                'demo :keymap
                '((("C-c a" . demo-a)
                   ([remap find-file] . demo-find-file)
                   ([C-f5] . demo-cf5)
                   ([(control ?c) ?a] . demo-ctrl-a)
                   ([(control ?c) (meta ?g)] . demo-cmg)
                   ([mode-line mouse-1] . demo-mouse)))))
         (keys (mapcar (lambda (a) (plist-get a :key)) args))
         (autoloads (use-package-autoloads/:keymap
                     'demo :keymap args)))
    (should (equal keys '("C-c a"
                          "<remap> <find-file>"
                          "C-<f5>"
                          "C-c a"
                          "C-c M-g"
                          "<mode-line> <mouse-1>")))
    (should (equal autoloads '((demo-a . command)
                               (demo-find-file . command)
                               (demo-cf5 . command)
                               (demo-ctrl-a . command)
                               (demo-cmg . command)
                               (demo-mouse . command))))
    (should-not (assq 'find-file autoloads))))

;;;; 3. Compile-time key normalization (error cases)

(ert-deftest use-package-keymap-test-key-normalization-errors ()
  "Reject invalid strings, empty/t/ambiguous vectors, and `kbd'."
  (dolist (bad-key '("C-c  a"
                     ""
                     []
                     [t]
                     [?\C-c t]
                     [C-i]
                     [C-m]
                     [?\e ?a]
                     [M-RET]
                     [nil]
                     [(nil)]
                     [remap]
                     [remap nil]
                     [remap a b]
                     (kbd "C-c a")
                     nil
                     123))
    (should-error
     (use-package-normalize/:keymap
      'demo :keymap (list (cons bad-key 'demo-cmd)))
     :type 'error)))

;;;; 4. Target classification, outer double-parens, and missing dot

(ert-deftest use-package-keymap-test-targets-and-autoloads ()
  "Verify all target kinds, autoload extraction, and outer parens."
  (let* ((form
          '(use-package demo
             :keymap
             ((("C-c 1" . demo-cmd-1)
               ("C-c 2" . #'demo-cmd-2)
               ("C-c 3" . ("Label Three" . demo-cmd-3))
               ("C-c 4" . ("Label Four" . #'demo-cmd-1))
               ("C-c 5" . nil)
               ("C-c 6" . (lambda () (interactive) :ok))
               ("C-c 7" . (menu-item "Item" ignore :enable t))
               ("C-c 8" . '(menu-item "Quoted" ignore))
               ("C-c 9" . "C-a C-k")
               ("C-c 0" . [?a ?b])
               ("C-c -" . `(menu-item "Dyn" ,#'ignore))))))
         (expanded (use-package-keymap-test--expand form t))
         (sets (use-package-keymap-test--find-forms
                expanded 'keymap-global-set))
         (autoloads (use-package-keymap-test--find-forms
                     expanded 'autoload)))
    (should (= (length sets) 11))
    (should (member '(keymap-global-set "C-c 1" #'demo-cmd-1) sets))
    (should (member '(keymap-global-set "C-c 2" #'demo-cmd-2) sets))
    (should (member '(keymap-global-set
                      "C-c 3" (cons "Label Three" #'demo-cmd-3))
                    sets))
    (should (member '(keymap-global-set
                      "C-c 4" (cons "Label Four" #'demo-cmd-1))
                    sets))
    (should (member '(keymap-global-set "C-c 5" nil) sets))
    (should (member '(keymap-global-set
                      "C-c 6" (lambda () (interactive) :ok))
                    sets))
    (should (member '(keymap-global-set
                      "C-c 7" '(menu-item "Item" ignore :enable t))
                    sets))
    (should (member '(keymap-global-set
                      "C-c 8" '(menu-item "Quoted" ignore))
                    sets))
    (should (member '(keymap-global-set "C-c 9" "C-a C-k") sets))
    (should (member '(keymap-global-set "C-c 0" [?a ?b]) sets))
    (should (member '(keymap-global-set
                      "C-c -" `(menu-item "Dyn" ,#'ignore))
                    sets))
    ;; Only demo-cmd-1, demo-cmd-2, demo-cmd-3 should be autoloaded.
    (should (= (length autoloads) 3))
    (should (equal (mapcar #'cadr autoloads)
                   '(#'demo-cmd-1 #'demo-cmd-2 #'demo-cmd-3))))
  ;; Verify single-entry, multi-entry, and double-paren `:map'.
  (let* ((single (use-package-keymap-test--expand
                  '(use-package demo :keymap ("C-c a" . demo-a)) t))
         (multi (use-package-keymap-test--expand
                 '(use-package demo
                    :keymap (("C-c a" . demo-a) ("C-c b" . demo-b)))
                 t))
         (dmap (use-package-keymap-test--expand
                '(use-package demo
                   :keymap ((:map demo-map ("a" . demo-a))))
                t)))
    (should (member '(keymap-global-set "C-c a" #'demo-a)
                    (use-package-keymap-test--flatten single)))
    (should (= (length (use-package-keymap-test--find-forms
                        multi 'keymap-global-set))
               2))
    (should (member '(with-eval-after-load 'demo
                       (keymap-set demo-map "a" #'demo-a))
                    (use-package-keymap-test--flatten dmap)))))

(ert-deftest use-package-keymap-test-missing-dot-and-nesting-errors ()
  "Reject missing-dot pairs, malformed targets, and nested lists."
  (dolist (bad-arg '(("C-c a" my-cmd)
                     (("C-c a" my-cmd))
                     (("C-c a" #'my-cmd))
                     (("C-c a" "Label" my-cmd))
                     (("C-c a" . ("Label" my-cmd)))
                     (("C-c a" nil))
                     (("C-c a" . (lambda)))
                     (("C-c a" . (lambda 123)))
                     (("C-c a" . (lambda () . 123)))
                     (("C-c a" . (menu-item "Short")))
                     (("C-c a" . '(menu-item "Short")))
                     (:autoload-keymap ("C-c p" foo-map))
                     (:autoload-keymap ("C-c p" . ("Lbl" foo-map)))
                     (:map demo-map (("C-c a" . my-cmd)))
                     (((("C-c a" . my-cmd))))
                     nil))
    (should-error
     (use-package-normalize/:keymap 'demo :keymap (list bad-arg))
     :type 'error)))

;;;; 5. `:remove' (REMOVE = t) vs `(KEY . nil)' inheritance

(defvar use-package-keymap-test--parent-map nil)
(defvar use-package-keymap-test--child-map nil)

(ert-deftest use-package-keymap-test-remove-vs-nil-inheritance ()
  "Verify `:remove' restores inheritance while nil blocks it."
  (let ((use-package-keymap-test--parent-map (make-sparse-keymap))
        (use-package-keymap-test--child-map (make-sparse-keymap)))
    (set-keymap-parent use-package-keymap-test--child-map
                       use-package-keymap-test--parent-map)
    (keymap-set use-package-keymap-test--parent-map "a" #'ignore)
    (keymap-set use-package-keymap-test--parent-map "b" #'ignore)
    (keymap-set use-package-keymap-test--parent-map "c" #'ignore)
    (keymap-set use-package-keymap-test--parent-map "d" #'ignore)
    (keymap-set use-package-keymap-test--child-map "a" #'forward-char)
    (keymap-set use-package-keymap-test--child-map "b" #'forward-char)
    (keymap-set use-package-keymap-test--child-map "c" #'forward-char)
    (keymap-set use-package-keymap-test--child-map "d" #'forward-char)
    (let ((form
           '(use-package upk-test-remove
              :keymap (:map use-package-keymap-test--child-map
                            :package nil
                            ("a" . nil)
                            :remove "b"
                            :remove ("c" "d")))))
      (eval form t)
      (should-not
       (keymap-lookup use-package-keymap-test--child-map "a"))
      (should
       (eq (keymap-lookup use-package-keymap-test--child-map "b")
           #'ignore))
      (should
       (eq (keymap-lookup use-package-keymap-test--child-map "c")
           #'ignore))
      (should
       (eq (keymap-lookup use-package-keymap-test--child-map "d")
           #'ignore))))
  ;; Legacy `:unset' directive is not accepted.
  (should-error
   (use-package-normalize/:keymap 'demo :keymap '((:unset "C-c a")))
   :type 'error))

;;;; 6. `:map', `:package', coalescing, and `:package' errors

(ert-deftest use-package-keymap-test-map-package-and-coalescing ()
  "Verify `:map', `:package', coalescing, and compile-time `defvar'."
  (let* ((form
          '(use-package demo
             :keymap (:map (c-mode-map c++-mode-map)
                           :package cc-mode
                           ("C-c a" . demo-a)
                           :remove "C-c b"
                           :map demo-mode-map
                           ("C-c c" . demo-c)
                           :map ready-map
                           :package nil
                           ("C-c d" . demo-d)
                           :map global-map
                           ("C-c e" . demo-e))))
         (expanded-full (use-package-keymap-test--expand form nil))
         (expanded-min (use-package-keymap-test--expand form t))
         (after-loads (use-package-keymap-test--find-forms
                       expanded-min 'with-eval-after-load))
         (ewc-forms (use-package-keymap-test--find-forms
                     expanded-full 'eval-when-compile)))
    ;; Two coalesced `with-eval-after-load' blocks: cc-mode and demo.
    (should (= (length after-loads) 2))
    (should (equal (nth 0 after-loads)
                   '(with-eval-after-load 'cc-mode
                      (keymap-set c-mode-map "C-c a" #'demo-a)
                      (keymap-set c++-mode-map "C-c a" #'demo-a)
                      (keymap-unset c-mode-map "C-c b" t)
                      (keymap-unset c++-mode-map "C-c b" t))))
    (should (equal (nth 1 after-loads)
                   '(with-eval-after-load 'demo
                      (keymap-set demo-mode-map "C-c c" #'demo-c))))
    ;; Immediate local map and global map bindings exist at top level.
    (should (member '(keymap-set ready-map "C-c d" #'demo-d)
                    (use-package-keymap-test--flatten expanded-min)))
    (should (member '(keymap-global-set "C-c e" #'demo-e)
                    (use-package-keymap-test--flatten expanded-min)))
    ;; Non-minimal expansion emits `eval-when-compile' `defvar's.
    (should (member '(eval-when-compile
                       (defvar c-mode-map)
                       (defvar c++-mode-map)
                       (defvar demo-mode-map)
                       (defvar ready-map))
                    ewc-forms))
    ;; Minimal expansion omits `eval-when-compile' outside bytecomp.
    (should-not (use-package-keymap-test--find-forms
                 expanded-min 'eval-when-compile))))

(ert-deftest use-package-keymap-test-map-and-package-errors ()
  "Reject invalid `:map' lists and misplaced `:package' directives."
  (dolist (bad-clauses
           '((:map nil ("a" . demo-a))
             (:map (demo-map ("a" . demo-a)))
             (:map (global-map demo-map) ("a" . demo-a))
             (:package other ("a" . demo-a))
             (:map global-map :package other ("a" . demo-a))
             (:map demo-map ("a" . demo-a) :package other)
             (:map demo-map :remove "a" :package other)
             (:map demo-map :package p1 :package p2 ("a" . demo-a))
             (:map demo-map :package "str" ("a" . demo-a))))
    (should-error
     (use-package-normalize/:keymap 'demo :keymap (list bad-clauses))
     :type 'error)))

;;;; 7. `:keymap*' override priority and forbidden directives

(ert-deftest use-package-keymap-test-keymap-star ()
  "Verify `:keymap*' overrides local maps and rejects `:map' forms."
  (use-package-keymap-test--with-override-map
    (let ((local-map (make-sparse-keymap)))
      (keymap-set local-map "C-c o" #'ignore)
      (eval '(use-package upk-star-demo
               :keymap* ("C-c o" . forward-char))
            t)
      (with-temp-buffer
        (use-local-map local-map)
        (should (eq (key-binding (kbd "C-c o")) #'forward-char)))
      (eval '(use-package upk-star-demo
               :keymap* (:remove "C-c o"))
            t)
      (with-temp-buffer
        (use-local-map local-map)
        (should (eq (key-binding (kbd "C-c o")) #'ignore)))))
  (dolist (bad-clauses '((:map foo-map ("a" . demo-a))
                         (:package foo ("a" . demo-a))
                         (:prefix-map p-map :prefix "C-c p")
                         (:prefix "C-c p")
                         (:prefix-docstring "Doc.")))
    (should-error
     (use-package-normalize/:keymap*
      'demo :keymap* (list bad-clauses))
     :type 'error)))

;;;; 8. `:filter' expansion, lookup, reset, and mutual exclusion

(defvar use-package-keymap-test--filter-map nil)
(defvar use-package-keymap-test--filter-map-2 nil)
(defvar use-package-keymap-test--filter-flag nil)

(ert-deftest use-package-keymap-test-filter-behavior-and-reset ()
  "Verify 4-element `menu-item' `:filter' and reset across `:map'."
  (let ((use-package-keymap-test--filter-map (make-sparse-keymap))
        (use-package-keymap-test--filter-map-2 (make-sparse-keymap))
        (use-package-keymap-test--filter-flag nil)
        (form
         '(use-package upk-filter-demo
            :keymap (:map use-package-keymap-test--filter-map
                          :package nil
                          :filter use-package-keymap-test--filter-flag
                          ("a" . forward-char)
                          ("b" . ("Backward" . backward-char))
                          ("e" . (lambda () (interactive) :lam))
                          ("f" . "C-a C-k")
                          ("g" . [?x ?y])
                          :filter nil
                          ("c" . next-line)
                          :filter use-package-keymap-test--filter-flag
                          :map use-package-keymap-test--filter-map-2
                          :package nil
                          ("d" . previous-line)))))
    (let* ((expanded (use-package-keymap-test--expand form t))
           (sets (use-package-keymap-test--find-forms
                  expanded 'keymap-set)))
      ;; Labeled command must expand to 4-element `menu-item', never
      ;; `(cons LABEL #'cmd)' as the third argument.
      (should (member
               '(keymap-set
                 use-package-keymap-test--filter-map "b"
                 (list 'menu-item "Backward" #'backward-char
                       :filter
                       (lambda (cmd)
                         (when use-package-keymap-test--filter-flag
                           cmd))))
               sets))
      ;; Binding after `:map' switch must NOT have `:filter'.
      (should (member
               '(keymap-set
                 use-package-keymap-test--filter-map-2 "d"
                 #'previous-line)
               sets)))
    (eval form t)
    ;; Filter flag is nil: filtered keys return nil; unfiltered work.
    (should-not
     (keymap-lookup use-package-keymap-test--filter-map "a"))
    (should-not
     (keymap-lookup use-package-keymap-test--filter-map "b"))
    (should-not
     (keymap-lookup use-package-keymap-test--filter-map "e"))
    (should-not
     (keymap-lookup use-package-keymap-test--filter-map "f"))
    (should-not
     (keymap-lookup use-package-keymap-test--filter-map "g"))
    (should
     (eq (keymap-lookup use-package-keymap-test--filter-map "c")
         #'next-line))
    (should
     (eq (keymap-lookup use-package-keymap-test--filter-map-2 "d")
         #'previous-line))
    ;; Filter flag is t: filtered keys resolve to commands or macros.
    (setq use-package-keymap-test--filter-flag t)
    (should
     (eq (keymap-lookup use-package-keymap-test--filter-map "a")
         #'forward-char))
    (should
     (eq (keymap-lookup use-package-keymap-test--filter-map "b")
         #'backward-char))
    (should
     (functionp
      (keymap-lookup use-package-keymap-test--filter-map "e")))
    (should
     (equal (keymap-lookup use-package-keymap-test--filter-map "f")
            [?\C-a ?\C-k]))
    (should
     (equal (keymap-lookup use-package-keymap-test--filter-map "g")
            [?x ?y]))))

(ert-deftest use-package-keymap-test-filter-mutex-errors ()
  "Reject `:remove' and `:autoload-keymap' while `:filter' is active."
  (should-error
   (use-package-normalize/:keymap
    'demo :keymap '((:filter t :remove "C-c a")))
   :type 'error)
  (should-error
   (use-package-normalize/:keymap
    'demo :keymap '((:filter t :autoload-keymap ("C-c p" . foo-map))))
   :type 'error)
  (should-error
   (use-package-normalize/:keymap*
    'demo :keymap* '((:filter t :remove "C-c a")))
   :type 'error)
  (should-error
   (use-package-normalize/:keymap*
    'demo :keymap*
    '((:filter t :autoload-keymap ("C-c p" . foo-map))))
   :type 'error))

;;;; 9. `:prefix-map', `:prefix', `:prefix-docstring', and hot reload

(ert-deftest use-package-keymap-test-prefix-map-and-hot-reload ()
  "Verify prefix handshake, expansion, and interactive hot-reload."
  (let ((pmap-sym 'use-package-keymap-test--hot-prefix-map))
    (unwind-protect
        (use-package-keymap-test--with-global-map
          (let* ((form1
                  `(use-package upk-prefix-demo
                     :keymap
                     (:prefix-docstring "Hot prefix."
                                        :prefix "C-c h"
                                        :prefix-map ,pmap-sym
                                        ("a" . forward-char))))
                 (expanded
                  (use-package-keymap-test--expand form1 nil))
                 (flat (use-package-keymap-test--flatten expanded)))
            ;; `defvar-keymap' has only `:doc', no inline sub-keys.
            (should (member `(defvar-keymap ,pmap-sym
                               :doc "Hot prefix.")
                            flat))
            (should (member `(keymap-global-set "C-c h" ,pmap-sym)
                            flat))
            (should (member `(keymap-set ,pmap-sym "a" #'forward-char)
                            flat))
            ;; Prefix-created variable excluded from `compile-decls'.
            (should-not (use-package-keymap-test--find-forms
                         expanded 'eval-when-compile))
            (eval form1 t)
            (let ((orig-map (symbol-value pmap-sym)))
              (should (keymapp orig-map))
              (should (equal (documentation-property
                              pmap-sym 'variable-documentation)
                             "Hot prefix."))
              (should
               (eq (keymap-lookup (current-global-map) "C-c h a")
                   #'forward-char))
              ;; Simulate `C-M-x' re-evaluation with updated bindings.
              (eval `(use-package upk-prefix-demo
                       :keymap
                       (:prefix-map ,pmap-sym
                                    :prefix "C-c h"
                                    :prefix-docstring "Hot prefix."
                                    ("a" . backward-char)
                                    ("b" . next-line)))
                    t)
              (should (eq (symbol-value pmap-sym) orig-map))
              (should (eq (keymap-lookup orig-map "a")
                          #'backward-char))
              (should (eq (keymap-lookup orig-map "b")
                          #'next-line)))))
      (use-package-keymap-test--cleanup-symbol pmap-sym))))

(ert-deftest use-package-keymap-test-prefix-map-local-host ()
  "Verify `:prefix-map' under local `:map' uses host `:package'."
  (let* ((form
          '(use-package upk-local-prefix
             :keymap (:map outer-mode-map
                           :package outer-pkg
                           :prefix-map upk-sub-map
                           :prefix "C-c s"
                           ("a" . upk-sub-a))))
         (expanded (use-package-keymap-test--expand form nil))
         (flat (use-package-keymap-test--flatten expanded)))
    (should (member '(eval-when-compile (defvar outer-mode-map))
                    flat))
    (should-not (member '(defvar upk-sub-map) flat))
    (should (member '(defvar-keymap upk-sub-map) flat))
    (should (member '(with-eval-after-load 'outer-pkg
                       (keymap-set outer-mode-map "C-c s"
                                   upk-sub-map))
                    flat))
    (should (member '(keymap-set upk-sub-map "a" #'upk-sub-a) flat))))

(ert-deftest use-package-keymap-test-prefix-map-handshake-errors ()
  "Reject incomplete, non-adjacent, or duplicate prefix directives."
  (dolist (bad-clauses
           '((:prefix-map my-pmap ("a" . demo-a))
             (:prefix "C-c p" ("a" . demo-a))
             (:prefix-docstring "Doc." ("a" . demo-a))
             (:prefix-map my-pmap)
             (:prefix "C-c p")
             (:prefix-map my-pmap ("a" . demo-a) :prefix "C-c p")
             (:prefix-map m1 :prefix-map m2 :prefix "C-c p")
             (:prefix "C-c 1" :prefix "C-c 2" :prefix-map m1)
             (:prefix-map m1 :prefix "C-c p"
                          :prefix-docstring "A" :prefix-docstring "B")
             (:prefix-map m1 :prefix "C-c p" :prefix-docstring 42)
             (:prefix-map m1 :prefix "C-c p" :package other)))
    (should-error
     (use-package-normalize/:keymap 'demo :keymap (list bad-clauses))
     :type 'error)))

;;;; 10. `:autoload-keymap' global lifecycle and short-circuit

(ert-deftest use-package-keymap-test-autoload-keymap-global ()
  "Verify global `:autoload-keymap' shim, trigger, and short-circuit."
  (let ((pkg 'use-package-keymap-test--lazy-pkg)
        (map-sym 'use-package-keymap-test--lazy-map)
        (real-map (make-sparse-keymap)))
    (keymap-set real-map "x" #'forward-char)
    (unwind-protect
        (use-package-keymap-test--with-global-map
          (eval `(use-package ,pkg
                   :keymap (:autoload-keymap
                            (("C-c l" . ("Lazy" . ,map-sym))
                             ("C-c k" . ,map-sym))))
                t)
          (should (functionp
                   (keymap-lookup (current-global-map) "C-c k")))
          (let* ((sub (lookup-key (current-global-map) (kbd "C-c")))
                 (slot (cdr (assq ?l (cdr sub))))
                 (fn (keymap-lookup (current-global-map) "C-c l")))
            (should (consp slot))
            (should (equal (car slot) "Lazy"))
            (should (eq (cdr slot) fn))
            (should (functionp fn))
            ;; Simulate pressing `C-u C-c l' before package is loaded.
            (let ((current-prefix-arg '(4))
                  (prefix-arg nil)
                  (unread-command-events nil)
                  (loaded nil))
              (cl-letf (((symbol-function 'this-command-keys-vector)
                         (lambda () (kbd "C-c l")))
                        ((symbol-function 'require)
                         (lambda (feat &rest _)
                           (should (eq feat pkg))
                           (setq loaded t)
                           (set map-sym real-map)
                           (provide pkg)
                           pkg)))
                (funcall fn))
              (should loaded)
              (should (equal prefix-arg '(4)))
              (should (equal unread-command-events
                             (mapcar (lambda (ev) (cons t ev))
                                     (listify-key-sequence
                                      (kbd "C-c l")))))
              (let ((after-slot (cdr (assq ?l (cdr sub)))))
                (should (equal (car after-slot) "Lazy"))
                (should (eq (cdr after-slot) real-map)))
              (should
               (eq (keymap-lookup (current-global-map) "C-c l x")
                   #'forward-char))))
          ;; Already loaded: calling shim constructor short-circuits.
          (let ((direct (use-package-keymap--autoload
                         "C-c l" map-sym pkg nil "Lazy")))
            (should (equal (car direct) "Lazy"))
            (should (eq (cdr direct) real-map))))
      (setq features (delq pkg features))
      (use-package-keymap-test--cleanup-symbol map-sym))))

;;;; 11. `:autoload-keymap' local key, `:keymap*', and isolation

(defvar use-package-keymap-test--sim-ctl-x-map nil)

(ert-deftest use-package-keymap-test-autoload-keymap-local-and-star ()
  "Verify relative-key local replace, full-key replay, and isolation."
  (let ((pkg 'use-package-keymap-test--shared-pkg)
        (map-sym 'use-package-keymap-test--shared-map)
        (real-map (make-sparse-keymap))
        (use-package-keymap-test--sim-ctl-x-map (make-sparse-keymap)))
    (keymap-set real-map "f" #'next-line)
    (unwind-protect
        (use-package-keymap-test--with-override-map
          (eval
           `(use-package ,pkg
              :keymap (:map use-package-keymap-test--sim-ctl-x-map
                            :package nil
                            :autoload-keymap ("p" . ,map-sym))
              :keymap* (:autoload-keymap ("M-p" . ,map-sym)))
           t)
          (let ((local-shim
                 (keymap-lookup
                  use-package-keymap-test--sim-ctl-x-map "p"))
                (star-shim
                 (keymap-lookup
                  use-package-keymap-override-map "M-p")))
            (should (functionp local-shim))
            (should (functionp star-shim))
            ;; Two closures must be completely isolated objects.
            (should-not (eq local-shim star-shim))
            ;; Trigger `C-x p': replace relative `"p"' in local map
            ;; while prepending `[?\C-x ?p]' ahead of tail events.
            (let ((unread-command-events (list ?z))
                  (prefix-arg nil)
                  (current-prefix-arg nil))
              (cl-letf (((symbol-function 'this-command-keys-vector)
                         (lambda () [?\C-x ?p]))
                        ((symbol-function 'require)
                         (lambda (feat &rest _)
                           (when (eq feat pkg)
                             (set map-sym real-map)
                             (provide pkg)
                             pkg))))
                (funcall local-shim))
              (should (eq (keymap-lookup
                           use-package-keymap-test--sim-ctl-x-map "p")
                          real-map))
              (should
               (eq (keymap-lookup
                    use-package-keymap-test--sim-ctl-x-map "p f")
                   #'next-line))
              (should (equal unread-command-events
                             '((t . 24) (t . 112) ?z))))
            ;; Override map still holds its own shim until fired.
            (should (eq (keymap-lookup
                         use-package-keymap-override-map "M-p")
                        star-shim))
            (let ((unread-command-events nil)
                  (prefix-arg nil)
                  (current-prefix-arg nil))
              (cl-letf (((symbol-function 'this-command-keys-vector)
                         (lambda () (kbd "M-p"))))
                (funcall star-shim))
              (should (eq (keymap-lookup
                           use-package-keymap-override-map "M-p")
                          real-map))
              (should (equal unread-command-events
                             (mapcar (lambda (ev) (cons t ev))
                                     (listify-key-sequence
                                      (kbd "M-p"))))))))
      (setq features (delq pkg features))
      (use-package-keymap-test--cleanup-symbol map-sym))))

;;;; 12. `:autoload-keymap' error paths and circuit breaker

(ert-deftest use-package-keymap-test-autoload-circuit-breaker ()
  "Verify load failure, missing map, and shim loop circuit breaker."
  (let ((missing-pkg 'use-package-keymap-test--missing-pkg)
        (bad-pkg 'use-package-keymap-test--bad-pkg)
        (loop-pkg 'use-package-keymap-test--loop-pkg)
        (loop-map-sym 'use-package-keymap-test--loop-map)
        (target-map (make-sparse-keymap)))
    (unwind-protect
        (progn
          ;; Case 1: `require' fails.
          (let ((shim (use-package-keymap--autoload
                       "p" 'some-map missing-pkg target-map)))
            (keymap-set target-map "p" shim)
            (should-error (funcall shim) :type 'error))
          ;; Case 2: `require' succeeds but variable is not a keymap.
          (let ((shim (use-package-keymap--autoload
                       "q" 'not-a-map bad-pkg target-map)))
            (keymap-set target-map "q" shim)
            (cl-letf (((symbol-function 'require)
                       (lambda (feat &rest _)
                         (when (eq feat bad-pkg)
                           (provide bad-pkg)
                           bad-pkg))))
              (should-error (funcall shim) :type 'error)))
          ;; Case 3: self-referential / unreplaced shim trips breaker
          ;; and must NOT pollute `unread-command-events'.
          (let* ((shim (use-package-keymap--autoload
                        "r" loop-map-sym loop-pkg target-map))
                 (unread-command-events nil))
            (keymap-set target-map "r" shim)
            (cl-letf (((symbol-function 'this-command-keys-vector)
                       (lambda () (kbd "r")))
                      ((symbol-function 'require)
                       (lambda (feat &rest _)
                         (when (eq feat loop-pkg)
                           (set loop-map-sym (make-sparse-keymap))
                           (provide loop-pkg)
                           loop-pkg)))
                      ((symbol-function 'keymap-set)
                       (lambda (&rest _) nil)))
              (should-error (funcall shim) :type 'error)
              (should-not unread-command-events))))
      (setq features (delq bad-pkg (delq loop-pkg features)))
      (use-package-keymap-test--cleanup-symbol loop-map-sym))))

;;;; 13. `:init' executes before `:keymap' bindings (sandwich order)

(defvar use-package-keymap-test--init-map nil)
(defvar use-package-keymap-test--order-log nil)

(ert-deftest use-package-keymap-test-init-before-keymap-order ()
  "Verify `:init' runs before `:keymap' bindings and merging works."
  (let ((use-package-keymap-test--init-map nil)
        (use-package-keymap-test--order-log nil))
    (let* ((form
            '(use-package upk-order-demo
               :init
               (push 'init use-package-keymap-test--order-log)
               (setq use-package-keymap-test--init-map
                     (make-sparse-keymap))
               :keymap (:map use-package-keymap-test--init-map
                             :package nil
                             ("a" . forward-char))
               :keymap (:map use-package-keymap-test--init-map
                             :package nil
                             ("b" . backward-char))))
           (expanded (use-package-keymap-test--expand form t))
           (flat (use-package-keymap-test--flatten expanded))
           (pos-init (cl-position
                      '(push 'init use-package-keymap-test--order-log)
                      flat :test #'equal))
           (pos-bind-a (cl-position
                        '(keymap-set use-package-keymap-test--init-map
                                     "a" #'forward-char)
                        flat :test #'equal))
           (pos-bind-b (cl-position
                        '(keymap-set use-package-keymap-test--init-map
                                     "b" #'backward-char)
                        flat :test #'equal)))
      (should pos-init)
      (should pos-bind-a)
      (should pos-bind-b)
      (should (< pos-init pos-bind-a pos-bind-b))
      (eval form t)
      (should (equal use-package-keymap-test--order-log '(init)))
      (should
       (eq (keymap-lookup use-package-keymap-test--init-map "a")
           #'forward-char))
      (should
       (eq (keymap-lookup use-package-keymap-test--init-map "b")
           #'backward-char)))))

;;;; 14. Byte-compilation zero warnings in both minimal and full modes

(ert-deftest use-package-keymap-test-byte-compile-zero-warnings ()
  "Verify byte-compiling user configs produces zero warnings."
  (dolist (minimal '(nil t))
    (let ((src-file (make-temp-file "upk-compile-" nil ".el"))
          (elc-file nil))
      (setq elc-file (concat src-file "c"))
      (unwind-protect
          (progn
            (with-temp-file src-file
              (insert
               ";;; upk.el --- Test -*- lexical-binding: t; -*-\n"
               "(eval-when-compile\n"
               "  (require 'use-package-keymap)\n"
               (format "  (setq use-package-expand-minimally %S))\n"
                       minimal)
               "(defvar upk-bc-flag nil)\n"
               "(use-package upk-bc-sample\n"
               "  :init\n"
               "  (setq upk-bc-flag t)\n"
               "  :keymap\n"
               "  ((\"C-c a\" . upk-bc-cmd-a)\n"
               "   (\"C-c b\" . (\"Cmd B\" . #'upk-bc-cmd-b))\n"
               "   ([remap find-file] . upk-bc-find-file)\n"
               "   ([C-f5] . (lambda () (interactive) upk-bc-flag))\n"
               "   (\"C-c m\" . (menu-item \"M\" ignore :enable t))\n"
               "   (\"C-c k\" . \"C-a C-k\")\n"
               "   (\"C-c n\" . nil)\n"
               "   :remove \"C-c u\"\n"
               "   :autoload-keymap (\"C-c p\" . upk-bc-ext-map)\n"
               "   :map upk-bc-mode-map\n"
               "   :filter upk-bc-flag\n"
               "   (\"a\" . upk-bc-local-a)\n"
               "   (\"b\" . (\"Local B\" . upk-bc-local-b))\n"
               "   :filter nil\n"
               "   :remove (\"x\" \"y\")\n"
               "   :map (upk-bc-m1 upk-bc-m2)\n"
               "   :package upk-bc-other\n"
               "   :autoload-keymap (\"z\" . (\"Z\" . upk-bc-z))\n"
               "   :prefix-map upk-bc-prefix-map\n"
               "   :prefix \"C-c q\"\n"
               "   :prefix-docstring \"Prefix map.\"\n"
               "   (\"q\" . upk-bc-prefix-q))\n"
               "  :keymap*\n"
               "  ((\"M-o\" . upk-bc-star-cmd)\n"
               "   :filter upk-bc-flag\n"
               "   (\"M-p\" . (\"Star P\" . upk-bc-star-p))\n"
               "   :filter nil\n"
               "   :remove \"M-u\"\n"
               "   :autoload-keymap (\"M-k\" . upk-bc-star-map)))\n"))
            (let ((inhibit-message t)
                  (byte-compile-error-on-warn t)
                  (byte-compile-log-warning-function
                   (lambda (string &rest _)
                     (error "Byte-compile warning (minimal=%S): %s"
                            minimal string))))
              (should (eq (byte-compile-file src-file) t))))
        (ignore-errors (delete-file src-file))
        (ignore-errors (delete-file elc-file))))))

;;;; 15. Autoload auto-registration and decoupled `init.elc' runtime

(defun use-package-keymap-test--run-child (args)
  "Run a batch child Emacs with ARGS and fail with output on error."
  (let ((emacs-bin (expand-file-name
                    invocation-name invocation-directory)))
    (with-temp-buffer
      (let ((code (apply #'call-process
                         emacs-bin nil t nil "-Q" "--batch" args)))
        (unless (= code 0)
          (ert-fail (format "Child Emacs exited %d:\n%s"
                            code (buffer-string))))))))

(ert-deftest use-package-keymap-test-autoloads-and-decoupled-elc ()
  "Verify package autoloads register lazily and support `init.elc'."
  (let* ((pkg-dir (make-temp-file "upk-pkg-" t))
         (src-lib (or (locate-library "use-package-keymap.el")
                      (error "Cannot locate use-package-keymap.el")))
         (copied-lib (expand-file-name
                      "use-package-keymap.el" pkg-dir))
         (autoloads (expand-file-name
                     "use-package-keymap-autoloads.el" pkg-dir))
         (init-el (expand-file-name "init.el" pkg-dir))
         (init-elc (expand-file-name "init.elc" pkg-dir)))
    (unwind-protect
        (progn
          (copy-file src-lib copied-lib t)
          (package-generate-autoloads "use-package-keymap" pkg-dir)
          (should (file-exists-p autoloads))
          ;; 1. Auto-register after `use-package' loads (no require).
          (use-package-keymap-test--run-child
           (list
            "-l" autoloads
            "--eval"
            (prin1-to-string
             '(progn
                (when (featurep 'use-package-keymap)
                  (error "Loaded eagerly"))
                (unless (keymapp use-package-keymap-override-map)
                  (error "Override map not initialized"))
                (unless (memq 'use-package-keymap--override-alist
                              emulation-mode-map-alists)
                  (error "Override alist not registered"))
                ;; Directly invoke autoloaded `use-package'.
                (eval '(use-package upk-auto-demo
                         :keymap ("C-c f" . forward-char)
                         :keymap* ("M-o" . backward-char))
                      t)
                (unless (featurep 'use-package-keymap)
                  (error "Did not auto-register"))
                (when (featurep 'bind-key)
                  (error "Loaded bind-key"))
                (unless (eq (keymap-lookup
                             (current-global-map) "C-c f")
                            #'forward-char)
                  (error "Global key not bound"))
                (unless (eq (keymap-lookup
                             use-package-keymap-override-map "M-o")
                            #'backward-char)
                  (error "Override key not bound"))))))
          ;; 2. Compile `init.el' using `(require 'use-package)' at
          ;; compile time, then run `init.elc' without `use-package'.
          (with-temp-file init-el
            (insert
             ";;; init.el --- Test -*- lexical-binding: t; -*-\n"
             "(eval-when-compile\n"
             "  (require 'use-package))\n"
             "(use-package upk-elc-demo\n"
             "  :keymap (\"C-c f\" . forward-char)\n"
             "  :keymap* (\"M-o\" . backward-char))\n"))
          (use-package-keymap-test--run-child
           (list
            "-l" autoloads
            "--eval"
            (prin1-to-string
             `(progn
                (require 'bytecomp)
                (let ((byte-compile-error-on-warn t))
                  (unless (eq (byte-compile-file ,init-el) t)
                    (error "Compile failed")))))))
          (should (file-exists-p init-elc))
          (use-package-keymap-test--run-child
           (list
            "-l" autoloads
            "-l" init-elc
            "--eval"
            (prin1-to-string
             '(progn
                ;; Neither `use-package' nor our .el was loaded.
                (when (featurep 'use-package-core)
                  (error "Feature `use-package-core' loaded"))
                (when (featurep 'use-package-keymap)
                  (error "Feature `use-package-keymap' loaded"))
                (unless (eq (keymap-lookup
                             (current-global-map) "C-c f")
                            #'forward-char)
                  (error "Global key missing"))
                (let ((local-map (make-sparse-keymap)))
                  (keymap-set local-map "M-o" #'ignore)
                  (with-temp-buffer
                    (use-local-map local-map)
                    (unless (eq (key-binding (kbd "M-o"))
                                #'backward-char)
                      (error "Override key did not win")))))))))
      (ignore-errors (delete-directory pkg-dir t)))))

(provide 'use-package-keymap-tests)
;;; use-package-keymap-tests.el ends here
