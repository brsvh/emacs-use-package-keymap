;;; use-package-keymap.el --- Keymap support for use-package -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bingshan Chang <chang@bingshan.org>

;; Author: Bingshan Chang <chang@bingshan.org>
;; Maintainer: Bingshan Chang <chang@bingshan.org>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: convenience, extensions
;; URL: https://github.com/brsvh/emacs-use-package-keymap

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

;; Native Emacs 29+ keymap keywords (`:keymap' and `:keymap*') for
;; `use-package', built directly on `keymap-set', `keymap-unset',
;; `keymap-global-set', `keymap-global-unset', and `defvar-keymap'
;; with zero dependency on `bind-key'.
;;
;; Supported clauses inside `:keymap':
;; - `(KEY . TARGET)' bindings (commands, labeled commands, lambdas,
;;   menu-items, keyboard macros, or `nil' to mask inheritance)
;; - `:map MAP' / `:map (MAP1 MAP2 ...)'
;; - `:package PKG' / `:package nil'
;; - `:prefix-map VAR' + `:prefix KEY' [+ `:prefix-docstring DOC']
;; - `:filter SEXP' / `:filter nil'
;; - `:remove KEY' / `:remove (KEY1 KEY2 ...)'
;; - `:autoload-keymap ENTRY' / `:autoload-keymap (ENTRY1 ...)'
;;
;; `:keymap*' binds into `use-package-keymap-override-map' (registered
;; in `emulation-mode-map-alists') and supports `:filter', `:remove',
;; `:autoload-keymap', and regular `(KEY . TARGET)' bindings.

;;; Code:

(require 'cl-lib)
(require 'use-package-core)

;;;; Override keymap

;;;###autoload
(defvar use-package-keymap-override-map (make-sparse-keymap)
  "High-priority global keymap populated by `:keymap*'.")

;;;###autoload
(defvar use-package-keymap--override-alist
  (list (cons t use-package-keymap-override-map))
  "Emulation mode map alist for `use-package-keymap-override-map'.")

;;;###autoload
(add-to-list 'emulation-mode-map-alists
             'use-package-keymap--override-alist)

;;;; Constants and predicates

(defvar use-package-keymap--dsl-keywords
  '(:map :package :prefix-map :prefix :prefix-docstring
         :filter :remove :autoload-keymap)
  "Directive keywords recognized inside `:keymap' clauses.")

(defvar use-package-keymap--star-forbidden-keywords
  '(:map :package :prefix-map :prefix :prefix-docstring)
  "Directive keywords forbidden inside `:keymap*' clauses.")

(defvar use-package-keymap--reserved-maps
  '(global-map use-package-keymap-override-map)
  "Keymap symbols that cannot be declared via `:prefix-map'.")

(defun use-package-keymap--valid-symbol-p (obj)
  "Return non-nil if OBJ is a non-nil, non-t, non-keyword symbol."
  (and (symbolp obj)
       (not (null obj))
       (not (eq obj t))
       (not (keywordp obj))))

(defun use-package-keymap--kbd-form-p (obj)
  "Return non-nil if OBJ is a `(kbd ...)' form."
  (and (consp obj) (eq (car obj) 'kbd)))

(defun use-package-keymap--key-head-p (obj)
  "Return non-nil if OBJ looks like a key specification head."
  (or (stringp obj)
      (vectorp obj)
      (use-package-keymap--kbd-form-p obj)))

(defun use-package-keymap--cmd-ref-symbol (obj)
  "Return command symbol from command reference OBJ, or nil.
OBJ may be a valid symbol `sym' or `(function sym)' (`#\\='sym')."
  (cond
   ((use-package-keymap--valid-symbol-p obj)
    obj)
   ((and (consp obj)
         (eq (car obj) 'function)
         (consp (cdr obj))
         (null (cddr obj))
         (use-package-keymap--valid-symbol-p (cadr obj)))
    (cadr obj))))

(defun use-package-keymap--missing-dot-p (target)
  "Return non-nil if TARGET looks like a pair missing a dot."
  (and (consp target)
       (or (null (cdr target))
           (and (stringp (car target))
                (consp (cdr target))))))

;;;; Compile-time key normalizer

(defun use-package-keymap--normalize-remap-vector (name keyword key)
  "Normalize `[remap CMD]' vector KEY for package NAME and KEYWORD."
  (unless (and (= (length key) 2)
               (use-package-keymap--valid-symbol-p (aref key 1)))
    (use-package-error
     (format "%s: %s: Invalid remap key %S; expected [remap CMD]"
             name keyword key)))
  (let ((str (format "<remap> <%s>" (symbol-name (aref key 1)))))
    (unless (key-valid-p str)
      (use-package-error
       (format "%s: %s: Remap key %S normalized to invalid key %S"
               name keyword key str)))
    str))

(defun use-package-keymap--normalize-event-vector (name keyword key)
  "Normalize non-remap key vector KEY for package NAME and KEYWORD."
  (let* ((raw-list (append key nil))
         (norm-orig
          (mapcar
           (lambda (ev)
             (let ((converted
                    (cond
                     ((null ev) nil)
                     ((consp ev)
                      (condition-case err
                          (event-convert-list ev)
                        (error
                         (use-package-error
                          (format
                           "%s: %s: Invalid event %S in key %S (%s)"
                           name keyword ev key
                           (error-message-string err))))))
                     (t ev))))
               (when (null converted)
                 (use-package-error
                  (format "%s: %s: Invalid nil event in key %S"
                          name keyword key)))
               converted))
           raw-list))
         (str
          (condition-case err
              (key-description key)
            (error
             (use-package-error
              (format "%s: %s: Cannot describe key vector %S (%s)"
                      name keyword key
                      (error-message-string err)))))))
    (unless (key-valid-p str)
      (use-package-error
       (format
        "%s: %s: Key vector %S cannot map to a valid key string\
 (got %S); use an explicit string such as \"TAB\" or \"<tab>\""
        name keyword key str)))
    (let ((norm-parsed (listify-key-sequence (key-parse str))))
      (unless (equal norm-orig norm-parsed)
        (use-package-error
         (format
          "%s: %s: Ambiguous key vector %S does not round-trip via\
 %S; use an explicit string such as \"<C-i>\" or \"TAB\""
          name keyword key str))))
    str))

(defun use-package-keymap--normalize-key (name keyword key)
  "Validate and normalize key specification KEY to a key string.
NAME and KEYWORD are included in compile-time error messages."
  (cond
   ((stringp key)
    (unless (key-valid-p key)
      (use-package-error
       (format "%s: %s: Invalid key string %S" name keyword key)))
    key)
   ((use-package-keymap--kbd-form-p key)
    (use-package-error
     (format "%s: %s: Do not wrap %S in `kbd'; write a plain string"
             name keyword key)))
   ((vectorp key)
    (cond
     ((= (length key) 0)
      (use-package-error
       (format "%s: %s: Empty key vector [] is not allowed"
               name keyword)))
     ((or (equal key [t]) (memq t (append key nil)))
      (use-package-error
       (format
        "%s: %s: Key %S uses default fallback slot `t', which has\
 no `keymap-set' string syntax; use `define-key' in `:config'"
        name keyword key)))
     ((eq (aref key 0) 'remap)
      (use-package-keymap--normalize-remap-vector name keyword key))
     (t
      (use-package-keymap--normalize-event-vector name keyword key))))
   (t
    (use-package-error
     (format "%s: %s: Invalid key specification %S"
             name keyword key)))))

;;;; Binding parsers

(defun use-package-keymap--parse-cmd-target (name keyword key item)
  "Classify and validate binding target in ITEM for KEY.
NAME and KEYWORD are included in error messages."
  (let ((target (cdr item)))
    (cond
     ((null target)
      (list :kind nil))
     ((use-package-keymap--cmd-ref-symbol target)
      (list :kind 'command
            :sym (use-package-keymap--cmd-ref-symbol target)))
     ((and (consp target)
           (stringp (car target))
           (use-package-keymap--cmd-ref-symbol (cdr target)))
      (list :kind 'labeled-command
            :label (car target)
            :sym (use-package-keymap--cmd-ref-symbol (cdr target))))
     ((and (consp target) (eq (car target) 'lambda))
      (unless (and (proper-list-p target)
                   (consp (cdr target))
                   (listp (cadr target)))
        (use-package-error
         (format "%s: %s: Malformed lambda binding for key %S: %S"
                 name keyword key target)))
      (list :kind 'lambda
            :form target))
     ((and (consp target) (eq (car target) 'menu-item))
      (unless (and (proper-list-p target) (>= (length target) 3))
        (use-package-error
         (format "%s: %s: Malformed menu-item for key %S: %S"
                 name keyword key target)))
      (list :kind 'menu-item
            :form target
            :quoted nil))
     ((and (consp target)
           (memq (car target) '(quote \`))
           (consp (cdr target))
           (null (cddr target))
           (consp (cadr target))
           (eq (caadr target) 'menu-item))
      (let ((inner (cadr target)))
        (unless (and (proper-list-p inner) (>= (length inner) 3))
          (use-package-error
           (format "%s: %s: Malformed menu-item for key %S: %S"
                   name keyword key target))))
      (list :kind 'menu-item
            :form target
            :quoted t))
     ((or (stringp target) (vectorp target))
      (list :kind 'macro
            :value target))
     ((use-package-keymap--missing-dot-p target)
      (use-package-error
       (format
        "%s: %s: Binding %S must be a dotted pair (KEY . TARGET);\
 missing `.'?"
        name keyword item)))
     (t
      (use-package-error
       (format "%s: %s: Invalid binding target %S for key %S"
               name keyword target key))))))

(defun use-package-keymap--parse-cmd-binding (name keyword item)
  "Parse command binding ITEM `(KEY . TARGET)' for NAME and KEYWORD."
  (unless (consp item)
    (use-package-error
     (format "%s: %s: Expected (KEY . TARGET) binding, got %S"
             name keyword item)))
  (let* ((key (use-package-keymap--normalize-key
               name keyword (car item)))
         (target (use-package-keymap--parse-cmd-target
                  name keyword key item)))
    (list :key key :target target)))

(defun use-package-keymap--parse-var-binding (name keyword item)
  "Parse `:autoload-keymap' binding ITEM for NAME and KEYWORD."
  (unless (consp item)
    (use-package-error
     (format
      "%s: %s: Expected (KEY . MAP-VAR) in `:autoload-keymap', got %S"
      name keyword item)))
  (let ((key (use-package-keymap--normalize-key
              name keyword (car item)))
        (target (cdr item)))
    (cond
     ((use-package-keymap--valid-symbol-p target)
      (list :key key :map-var target :label nil))
     ((and (consp target)
           (stringp (car target))
           (use-package-keymap--valid-symbol-p (cdr target)))
      (list :key key :map-var (cdr target) :label (car target)))
     ((use-package-keymap--missing-dot-p target)
      (use-package-error
       (format
        "%s: %s: `:autoload-keymap' entry %S must be a dotted pair\
 (KEY . MAP-VAR); missing `.'?"
        name keyword item)))
     (t
      (use-package-error
       (format
        "%s: %s: Invalid `:autoload-keymap' target %S for key %S"
        name keyword target key))))))

;;;; Top-level argument unwrapping and LL(1) streaming parser

(defun use-package-keymap--unwrap-clauses (name keyword args)
  "Extract the clause list from raw ARGS for NAME and KEYWORD.
Supports a single `(KEY . TARGET)' entry, a list of clauses, and
at most one outermost double-parenthesized wrapper."
  (unless (and (consp args) (null (cdr args)))
    (use-package-error
     (format "%s: %s: Expected a single binding or clause list"
             name keyword)))
  (let* ((form (car args))
         (clauses
          (cond
           ((not (consp form))
            (use-package-error
             (format "%s: %s: Expected binding or clause list, got %S"
                     name keyword form)))
           ((keywordp (car form))
            form)
           ((use-package-keymap--key-head-p (car form))
            (list form))
           ((consp (car form))
            (if (and (null (cdr form))
                     (consp (car form))
                     (or (keywordp (caar form))
                         (and (consp (caar form))
                              (not (use-package-keymap--kbd-form-p
                                    (caar form))))))
                (car form)
              form))
           ((not (proper-list-p form))
            (list form))
           (t
            (use-package-error
             (format "%s: %s: Invalid clause list starting with %S"
                     name keyword (car form)))))))
    (unless (and (consp clauses) (proper-list-p clauses))
      (use-package-error
       (format "%s: %s: Clause list must be a non-empty proper list"
               name keyword)))
    clauses))

(defun use-package-keymap--parse-map-arg (name keyword arg)
  "Validate `:map' argument ARG for NAME and KEYWORD.
Return a deduplicated list of keymap variable symbols."
  (let ((maps
         (cond
          ((use-package-keymap--valid-symbol-p arg)
           (list arg))
          ((and (consp arg)
                (proper-list-p arg)
                (cl-every #'use-package-keymap--valid-symbol-p arg))
           (delete-dups (copy-sequence arg)))
          (t
           (use-package-error
            (format
             "%s: %s: `:map' expects a keymap symbol or list of\
 symbols, got %S"
             name keyword arg))))))
    (when (and (memq 'global-map maps)
               (cl-some (lambda (m) (not (eq m 'global-map))) maps))
      (use-package-error
       (format
        "%s: %s: Cannot mix `global-map' with local keymaps in\
 `:map' %S; declare them separately"
        name keyword arg)))
    maps))

(defun use-package-keymap--parse-remove-arg (name keyword arg)
  "Validate `:remove' argument ARG and return normalized key strings.
NAME and KEYWORD are included in error messages."
  (cond
   ((use-package-keymap--key-head-p arg)
    (list (use-package-keymap--normalize-key name keyword arg)))
   ((and (consp arg) (proper-list-p arg))
    (mapcar (lambda (k)
              (use-package-keymap--normalize-key name keyword k))
            arg))
   (t
    (use-package-error
     (format
      "%s: %s: `:remove' expects a key or non-empty key list, got %S"
      name keyword arg)))))

(defun use-package-keymap--parse-autoload-arg (name keyword arg)
  "Validate `:autoload-keymap' argument ARG for NAME and KEYWORD.
Return a list of parsed `(:key K :map-var V :label L)' plists."
  (unless (consp arg)
    (use-package-error
     (format
      "%s: %s: `:autoload-keymap' expects a binding or list, got %S"
      name keyword arg)))
  (let ((entries
         (cond
          ((use-package-keymap--key-head-p (car arg))
           (list arg))
          ((and (consp (car arg)) (proper-list-p arg))
           arg)
          ((not (proper-list-p arg))
           (list arg))
          (t
           (use-package-error
            (format
             "%s: %s: Invalid `:autoload-keymap' argument %S"
             name keyword arg))))))
    (mapcar (lambda (entry)
              (use-package-keymap--parse-var-binding
               name keyword entry))
            entries)))

(defun use-package-keymap--require-arg (name keyword directive tail)
  "Ensure TAIL has a following argument for DIRECTIVE.
NAME and KEYWORD are included in error messages."
  (unless (consp (cdr tail))
    (use-package-error
     (format "%s: %s: Missing argument after %s"
             name keyword directive)))
  (cadr tail))

(defun use-package-keymap--parse-clauses (name keyword clauses star-p)
  "Parse CLAUSES for NAME and KEYWORD into normalized action records.
When STAR-P is non-nil, enforce `:keymap*' restrictions and target
`use-package-keymap-override-map'."
  (let* ((pkg-name (use-package-as-symbol name))
         (current-maps (if star-p
                           '(use-package-keymap-override-map)
                         '(global-map)))
         (current-pkg nil)
         (current-filter nil)
         (is-local-map nil)
         (map-has-entries nil)
         (map-has-package nil)
         (prefix-active nil)
         (prefix-var nil)
         (prefix-key nil)
         (prefix-doc nil)
         (prefix-has-doc nil)
         (actions nil)
         (resolve-pkg
          (lambda ()
            (if (eq current-pkg t) pkg-name current-pkg)))
         (finalize-prefix
          (lambda ()
            (when prefix-active
              (unless (and prefix-var prefix-key)
                (use-package-error
                 (format
                  "%s: %s: `:prefix-map' and `:prefix' must be\
 declared together as adjacent directives"
                  name keyword)))
              (push (list :kind 'defvar-keymap
                          :var prefix-var
                          :doc prefix-doc
                          :pkg nil)
                    actions)
              (push (list :kind 'attach-prefix
                          :maps current-maps
                          :key prefix-key
                          :var prefix-var
                          :pkg (funcall resolve-pkg))
                    actions)
              (setq current-maps (list prefix-var)
                    current-pkg nil
                    current-filter nil
                    is-local-map nil
                    map-has-entries t
                    map-has-package nil
                    prefix-active nil
                    prefix-var nil
                    prefix-key nil
                    prefix-doc nil
                    prefix-has-doc nil))))
         (tail clauses))
    (while tail
      (let ((token (car tail)))
        (cond
         ;; Prefix handshake directives.
         ((memq token '(:prefix-map :prefix :prefix-docstring))
          (when star-p
            (use-package-error
             (format "%s: %s: %s is not allowed in `:keymap*'"
                     name keyword token)))
          (let ((arg (use-package-keymap--require-arg
                      name keyword token tail)))
            (setq prefix-active t)
            (pcase token
              (:prefix-map
               (when prefix-var
                 (use-package-error
                  (format "%s: %s: Duplicate `:prefix-map' directive"
                          name keyword)))
               (when (or (not
                          (use-package-keymap--valid-symbol-p arg))
                         (memq arg use-package-keymap--reserved-maps))
                 (use-package-error
                  (format "%s: %s: Invalid `:prefix-map' symbol %S"
                          name keyword arg)))
               (setq prefix-var arg))
              (:prefix
               (when prefix-key
                 (use-package-error
                  (format "%s: %s: Duplicate `:prefix' directive"
                          name keyword)))
               (setq prefix-key
                     (use-package-keymap--normalize-key
                      name keyword arg)))
              (:prefix-docstring
               (when prefix-has-doc
                 (use-package-error
                  (format
                   "%s: %s: Duplicate `:prefix-docstring' directive"
                   name keyword)))
               (unless (stringp arg)
                 (use-package-error
                  (format
                   "%s: %s: `:prefix-docstring' expects a string,\
 got %S"
                   name keyword arg)))
               (setq prefix-doc arg
                     prefix-has-doc t)))
            (setq tail (cddr tail))))

         ;; Any other token closes an active prefix handshake first.
         (t
          (funcall finalize-prefix)
          (cond
           ((and star-p
                 (memq token
                       use-package-keymap--star-forbidden-keywords))
            (use-package-error
             (format "%s: %s: %s is not allowed in `:keymap*'"
                     name keyword token)))

           ((eq token :map)
            (let* ((arg (use-package-keymap--require-arg
                         name keyword :map tail))
                   (maps (use-package-keymap--parse-map-arg
                          name keyword arg))
                   (global-p (equal maps '(global-map))))
              (setq current-maps maps
                    current-pkg (if global-p nil t)
                    current-filter nil
                    is-local-map (not global-p)
                    map-has-entries nil
                    map-has-package nil
                    tail (cddr tail))))

           ((eq token :package)
            (let ((arg (use-package-keymap--require-arg
                        name keyword :package tail)))
              (unless is-local-map
                (use-package-error
                 (format
                  "%s: %s: `:package' is only allowed after a\
 non-global `:map'"
                  name keyword)))
              (when map-has-entries
                (use-package-error
                 (format
                  "%s: %s: `:package' must appear before any bindings\
 or actions in its `:map' block"
                  name keyword)))
              (when map-has-package
                (use-package-error
                 (format
                  "%s: %s: Duplicate `:package' in the same `:map'\
 block"
                  name keyword)))
              (unless (or (null arg)
                          (use-package-keymap--valid-symbol-p arg))
                (use-package-error
                 (format
                  "%s: %s: `:package' expects a package symbol or\
 nil, got %S"
                  name keyword arg)))
              (setq current-pkg arg
                    map-has-package t
                    tail (cddr tail))))

           ((eq token :filter)
            (let ((arg (use-package-keymap--require-arg
                        name keyword :filter tail)))
              (when (memq arg use-package-keymap--dsl-keywords)
                (use-package-error
                 (format
                  "%s: %s: Missing expression after `:filter' before\
 %s"
                  name keyword arg)))
              (setq current-filter arg
                    tail (cddr tail))))

           ((eq token :remove)
            (when current-filter
              (use-package-error
               (format
                "%s: %s: `:remove' cannot be used while `:filter' is\
 active; clear it with `:filter nil' first"
                name keyword)))
            (let* ((arg (use-package-keymap--require-arg
                         name keyword :remove tail))
                   (keys (use-package-keymap--parse-remove-arg
                          name keyword arg))
                   (pkg (funcall resolve-pkg)))
              (setq map-has-entries t)
              (dolist (k keys)
                (push (list :kind 'remove
                            :maps current-maps
                            :key k
                            :pkg pkg)
                      actions))
              (setq tail (cddr tail))))

           ((eq token :autoload-keymap)
            (when current-filter
              (use-package-error
               (format
                "%s: %s: `:autoload-keymap' cannot be used while\
 `:filter' is active; clear it with `:filter nil' first"
                name keyword)))
            (let* ((arg (use-package-keymap--require-arg
                         name keyword :autoload-keymap tail))
                   (entries (use-package-keymap--parse-autoload-arg
                             name keyword arg))
                   (pkg (funcall resolve-pkg)))
              (setq map-has-entries t)
              (dolist (entry entries)
                (push (list :kind 'autoload-keymap
                            :maps current-maps
                            :key (plist-get entry :key)
                            :map-var (plist-get entry :map-var)
                            :label (plist-get entry :label)
                            :source-pkg pkg-name
                            :pkg pkg)
                      actions))
              (setq tail (cddr tail))))

           ((keywordp token)
            (use-package-error
             (format "%s: %s: Unknown directive %s"
                     name keyword token)))

           (t
            (let ((binding (use-package-keymap--parse-cmd-binding
                            name keyword token)))
              (setq map-has-entries t)
              (push (list :kind 'bind
                          :maps current-maps
                          :key (plist-get binding :key)
                          :target (plist-get binding :target)
                          :filter current-filter
                          :pkg (funcall resolve-pkg))
                    actions)
              (setq tail (cdr tail)))))))))
    (funcall finalize-prefix)
    (nreverse actions)))

;;;; Runtime `:autoload-keymap' shim

;;;###autoload
(defun use-package-keymap--autoload
    (key keymap-symbol package target-map &optional label)
  "Return KEYMAP-SYMBOL from PACKAGE or a lazy-loading shim closure.
KEY is the normalized key string relative to TARGET-MAP (or nil for
the current global keymap).  When LABEL is non-nil, wrap the keymap
or shim closure in `(LABEL . VALUE)'.

If PACKAGE is already loaded and KEYMAP-SYMBOL already holds a
keymap, return that keymap immediately without creating a shim."
  (if (and (featurep package)
           (boundp keymap-symbol)
           (keymapp (symbol-value keymap-symbol)))
      (let ((real-map (symbol-value keymap-symbol)))
        (if label (cons label real-map) real-map))
    (let (shim-fn)
      (setq shim-fn
            (lambda ()
              (interactive)
              (let ((saved-prefix-arg current-prefix-arg)
                    (full-keys (this-command-keys-vector))
                    (actual-target-map
                     (or target-map (current-global-map))))
                (unless (require package nil t)
                  (error "Cannot load package `%s' for keymap `%s'"
                         package keymap-symbol))
                (unless (and (boundp keymap-symbol)
                             (keymapp (symbol-value keymap-symbol)))
                  (error "Package `%s' failed to define keymap `%s'"
                         package keymap-symbol))
                (let* ((real-map (symbol-value keymap-symbol))
                       (replacement
                        (if label
                            (cons label real-map)
                          real-map)))
                  (keymap-set actual-target-map key replacement)
                  (let ((now (keymap-lookup
                              actual-target-map key nil t)))
                    (when (eq now shim-fn)
                      (error
                       "Autoload keymap `%s' for key %S still\
 resolves to shim"
                       keymap-symbol key)))
                  (setq prefix-arg saved-prefix-arg)
                  (setq unread-command-events
                        (nconc
                         (mapcar (lambda (ev) (cons t ev))
                                 (listify-key-sequence full-keys))
                         unread-command-events))))))
      (if label (cons label shim-fn) shim-fn))))

;;;; Code generation

(defun use-package-keymap--wrap-filter (label expr filter)
  "Wrap EXPR in a 4-element `menu-item' gated by FILTER with LABEL."
  `(list 'menu-item ,label ,expr
         :filter (lambda (cmd) (when ,filter cmd))))

(defun use-package-keymap--target-form (target filter)
  "Generate the definition expression for parsed TARGET and FILTER."
  (let ((kind (plist-get target :kind)))
    (cond
     ((null kind)
      nil)
     ((eq kind 'command)
      (let ((fn `#',(plist-get target :sym)))
        (if filter
            (use-package-keymap--wrap-filter "" fn filter)
          fn)))
     ((eq kind 'labeled-command)
      (let ((label (plist-get target :label))
            (fn `#',(plist-get target :sym)))
        (if filter
            (use-package-keymap--wrap-filter label fn filter)
          `(cons ,label ,fn))))
     ((eq kind 'lambda)
      (let ((form (plist-get target :form)))
        (if filter
            (use-package-keymap--wrap-filter "" form filter)
          form)))
     ((eq kind 'menu-item)
      (let* ((raw (plist-get target :form))
             (expr (if (plist-get target :quoted) raw `',raw)))
        (if filter
            (use-package-keymap--wrap-filter "" expr filter)
          expr)))
     ((eq kind 'macro)
      (let ((val (plist-get target :value)))
        (if filter
            (use-package-keymap--wrap-filter
             ""
             (if (stringp val) `(key-parse ,val) val)
             filter)
          val))))))

(defun use-package-keymap--set-form (map key value-form)
  "Generate a `keymap-global-set' or `keymap-set' form.
MAP is a keymap symbol, KEY is a normalized key string, and
VALUE-FORM is the binding expression."
  (if (eq map 'global-map)
      `(keymap-global-set ,key ,value-form)
    `(keymap-set ,map ,key ,value-form)))

(defun use-package-keymap--remove-form (map key)
  "Generate `keymap-global-unset' or `keymap-unset' with REMOVE = t.
MAP is a keymap symbol and KEY is a normalized key string."
  (if (eq map 'global-map)
      `(keymap-global-unset ,key t)
    `(keymap-unset ,map ,key t)))

(defun use-package-keymap--action-forms (action)
  "Expand normalized ACTION record into a list of Lisp forms."
  (let ((kind (plist-get action :kind)))
    (cond
     ((eq kind 'defvar-keymap)
      (let ((var (plist-get action :var))
            (doc (plist-get action :doc)))
        (list (if doc
                  `(defvar-keymap ,var :doc ,doc)
                `(defvar-keymap ,var)))))
     ((eq kind 'attach-prefix)
      (let ((key (plist-get action :key))
            (var (plist-get action :var)))
        (mapcar (lambda (m)
                  (use-package-keymap--set-form m key var))
                (plist-get action :maps))))
     ((eq kind 'bind)
      (let ((key (plist-get action :key))
            (val (use-package-keymap--target-form
                  (plist-get action :target)
                  (plist-get action :filter))))
        (mapcar (lambda (m)
                  (use-package-keymap--set-form m key val))
                (plist-get action :maps))))
     ((eq kind 'remove)
      (let ((key (plist-get action :key)))
        (mapcar (lambda (m)
                  (use-package-keymap--remove-form m key))
                (plist-get action :maps))))
     ((eq kind 'autoload-keymap)
      (let ((key (plist-get action :key))
            (map-var (plist-get action :map-var))
            (label (plist-get action :label))
            (source-pkg (plist-get action :source-pkg)))
        (mapcar
         (lambda (m)
           (let* ((target-arg (if (eq m 'global-map) nil m))
                  (shim-args
                   (append (list key `',map-var `',source-pkg
                                 target-arg)
                           (when label (list label))))
                  (shim-form `(use-package-keymap--autoload
                               ,@shim-args)))
             (use-package-keymap--set-form m key shim-form)))
         (plist-get action :maps)))))))

(defun use-package-keymap--generate-forms (actions)
  "Generate top-level forms from ACTIONS, coalescing adjacent hosts."
  (let (result pending-pkg pending-forms)
    (cl-flet ((flush ()
                (when pending-forms
                  (let ((ordered (nreverse pending-forms)))
                    (if pending-pkg
                        (push `(with-eval-after-load ',pending-pkg
                                 ,@ordered)
                              result)
                      (dolist (f ordered)
                        (push f result))))
                  (setq pending-pkg nil
                        pending-forms nil))))
      (dolist (action actions)
        (let ((pkg (plist-get action :pkg))
              (forms (use-package-keymap--action-forms action)))
          (unless (eq pkg pending-pkg)
            (flush)
            (setq pending-pkg pkg))
          (dolist (f forms)
            (push f pending-forms))))
      (flush))
    (nreverse result)))

(defun use-package-keymap--compile-decls (actions)
  "Return compile-time `defvar' forms for external maps in ACTIONS."
  (when (or (not use-package-expand-minimally)
            (bound-and-true-p byte-compile-current-file))
    (let (created-maps ext-maps)
      (dolist (action actions)
        (when (eq (plist-get action :kind) 'defvar-keymap)
          (push (plist-get action :var) created-maps)))
      (dolist (action actions)
        (dolist (m (plist-get action :maps))
          (unless (or (eq m 'global-map)
                      (eq m 'use-package-keymap-override-map)
                      (memq m created-maps)
                      (memq m ext-maps))
            (push m ext-maps))))
      (when ext-maps
        `((eval-when-compile
            ,@(mapcar (lambda (m) `(defvar ,m))
                      (nreverse ext-maps))))))))

;;;; `use-package' keyword hooks

;;;###autoload
(defun use-package-normalize/:keymap (name keyword args)
  "Normalize `:keymap' ARGS for package NAME and KEYWORD."
  (let ((clauses (use-package-keymap--unwrap-clauses
                  name keyword args)))
    (use-package-keymap--parse-clauses name keyword clauses nil)))

;;;###autoload
(defun use-package-normalize/:keymap* (name keyword args)
  "Normalize `:keymap*' ARGS for package NAME and KEYWORD."
  (let ((clauses (use-package-keymap--unwrap-clauses
                  name keyword args)))
    (use-package-keymap--parse-clauses name keyword clauses t)))

;;;###autoload
(defun use-package-autoloads/:keymap (_name _keyword args)
  "Extract deduplicated `(CMD . command)' autoloads from ARGS."
  (let (seen result)
    (dolist (action args)
      (when (eq (plist-get action :kind) 'bind)
        (let ((target (plist-get action :target)))
          (when (memq (plist-get target :kind)
                      '(command labeled-command))
            (let ((sym (plist-get target :sym)))
              (unless (memq sym seen)
                (push sym seen)
                (push (cons sym 'command) result)))))))
    (nreverse result)))

;;;###autoload
(defalias 'use-package-autoloads/:keymap*
  #'use-package-autoloads/:keymap)

;;;###autoload
(defun use-package-handler/:keymap (name _keyword args rest state)
  "Generate `use-package' expansion for `:keymap' on NAME.
ARGS are normalized action records; REST and STATE are forwarded to
`use-package-process-keywords'."
  (let ((compile-decls (use-package-keymap--compile-decls args))
        (body (use-package-process-keywords name rest state))
        (forms (use-package-keymap--generate-forms args)))
    (use-package-concat compile-decls body forms)))

;;;###autoload
(defalias 'use-package-handler/:keymap*
  #'use-package-handler/:keymap)

;;;; Keyword registration

(add-to-list 'use-package-deferring-keywords :keymap)
(add-to-list 'use-package-deferring-keywords :keymap*)

(let ((anchor (if (memq :bind use-package-keywords) :bind :init)))
  (unless (memq :keymap use-package-keywords)
    (setq use-package-keywords
          (use-package-list-insert
           :keymap use-package-keywords anchor)))
  (unless (memq :keymap* use-package-keywords)
    (setq use-package-keywords
          (use-package-list-insert
           :keymap* use-package-keywords anchor))))

;;;###autoload (with-eval-after-load 'use-package-core
;;;###autoload   (require 'use-package-keymap))

(provide 'use-package-keymap)
;;; use-package-keymap.el ends here
