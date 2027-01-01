;;; check-boundaries.el --- Enforce strict 5-layer DAG boundaries -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Static architecture verifier for `LispMachineLab/lispm-agent'.
;; Invoked by `make check-layers' and tests in `lispm-layers-test.el' to verify:
;;   1. Every file in `lisp/*.el' is assigned to one of the 5 DAG layers and
;;      listed in `Makefile' ELS.
;;   2. There are zero `require' cycles across `lisp/*.el'.
;;   3. Every `(require ...)' and `(declare-function ...)' targeting an in-repo
;;      module points strictly downward in both layer number and `Makefile' order.
;;   4. Lower layers (Layers 0-2) contain no direct `lispm-chat--' or
;;      `lispm-agents-roster-' references, and Layers 0-1 contain no
;;      top-level GUI package `require's.
;;   5. Zero duplicate `--' definitions across modules, zero cross-module
;;      `--' internal symbol references, and zero external `lispm-ui--*'
;;      or `lispm-auth--*' private symbol references.
;;   6. Every `.el' file under `lisp/' and `test/' stays within
;;      `lispm-boundaries-max-lines' (1,000 lines).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defconst lispm-boundaries-layers
  '((0 . ("lispm-i18n" "lispm-agents-context"))
    (1 . ("lispm-util" "lispm-secrets" "lispm-core" "lispm-policy" "lispm-documents" "lispm-workspace" "lispm-workspace-merge" "lispm-job" "lispm-sandbox"
          "lispm-services" "lispm-roles" "lispm-media" "lispm-transcript" "lispm-transcript-page" "lispm-transcript-resume"
          "lispm-anthropic" "lispm-openai" "lispm-openai-responses" "lispm-control-protocol" "lispm-api"
          "lispm-deftool-macros" "lispm-agents-core" "lispm-agents-sessions"
          "lispm-agents-terminals" "lispm-agents" "lispm-agents-actions" "lispm-agents-mcp"
          "lispm-agents-ide" "lispm-agents-claude" "lispm-agents-codex"))
    (2 . ("lispm-tool-buffers" "lispm-tool-core" "lispm-tool-permissions" "lispm-tool-search"
          "lispm-tool-builtins" "lispm-shell-classify" "lispm-tools"
          "lispm-elisp-worker" "lispm-elisp" "lispm-memory-git" "lispm-memory-store" "lispm-tasks"
          "lispm-memory" "lispm-blackboard"
          "lispm-inbox" "lispm-journal-policy" "lispm-journal" "lispm-merkle-kernel" "lispm-merkle" "lispm-merkle-continuation" "lispm-algebraic-plan" "lispm-merkle-dag" "lispm-session-prompt" "lispm-session-display" "lispm-session" "lispm-session-fork" "lispm-context-edit" "lispm-transcript-reader" "lispm-turns-request" "lispm-turns"
          "lispm-conditions" "lispm-monitor"
          "lispm-approval" "lispm-runtime" "lispm-control-plane"
          "lispm-agents-kernel-sessions"
          "lispm-lisp-check" "lispm-lisp" "lispm-lisp-macros"
          "lispm-collab-routes" "lispm-collab" "lispm-merge-queue" "lispm-mcp"))
    (3 . ("lispm-title" "lispm-episodes" "lispm-emacs" "lispm-develop-core"
          "lispm-develop" "lispm-skills-core" "lispm-skills"
          "lispm-agents-bridge"
          "lispm-mcp-server" "lispm-ground" "lispm-presentations"
          "lispm-inspect" "lispm-agents-roster" "lispm-settings"
          "lispm-oauth" "lispm-oauth-flows" "lispm-oauth-providers" "lispm-backend-form" "lispm-config-forms" "lispm-runtime-tools" "lispm-session-tools"
          "lispm-process-tools"))
    (4 . ("lispm-stage" "lispm-edits" "lispm-spotlight" "lispm-stage-runner"
          "lispm-shell-stage" "lispm-eval-stage" "lispm-chat-items" "lispm-chat-history"
          "lispm-chat-approval" "lispm-chat-view" "lispm-chat-commands" "lispm-chat-jump" "lispm-chat" "lispm-agents-work"
          "lispm-office-scope" "lispm-office-actions"
          "lispm-office-inspect" "lispm-office-selection" "lispm-office" "lispm-hyperbole"
          "lispm-bar-core" "lispm-bar" "lispm-batch" "lispm-agent" "lispm" "lispm-terminal")))
  "Mapping from integer layer (0..4) to list of module base names.")

(defconst lispm-boundaries-max-lines 1000
  "Maximum allowed line count for any `.el' file under `lisp/' or `test/'.")

(defconst lispm-boundaries-external-private-regexp
  "\\`lispm-\\(ui\\|auth\\)\\(-[a-z0-9-]+\\)?--"
  "Regexp matching private (`--') symbols owned by `lispm-ui' or `lispm-auth'.")

(defconst lispm-boundaries-layer1-allowed-ui-requires
  '("lispm-ui-base" "lispm-ui-i18n")
  "Non-GUI foundation `lispm-ui-*' modules permitted at load time in Layers 0-1.")

(defun lispm-boundaries--layer1-forbidden-gui-require-p (req)
  "Return non-nil when REQ is a GUI module forbidden at load time in Layers 0-1."
  (or (equal req "lispm-ui")
      (equal req "lispm-finder")
      (string-prefix-p "lispm-finder-" req)
      (and (string-prefix-p "lispm-ui-" req)
           (not (member req lispm-boundaries-layer1-allowed-ui-requires)))))

(defconst lispm-boundaries--root
  (file-name-directory (directory-file-name (file-name-directory (or load-file-name buffer-file-name))))
  "Repository root containing `lisp/' and `Makefile'.")

(defun lispm-boundaries--layer-table ()
  "Return hash table mapping module name string -> integer layer."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (entry lispm-boundaries-layers)
      (dolist (mod (cdr entry))
        (puthash mod (car entry) table)))
    table))

(defun lispm-boundaries--makefile-els (root)
  "Extract ordered list of module base names from `Makefile' ELS in ROOT."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "Makefile" root))
    (let (in-els mods)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
          (when (string-match "^ELS[ \t]*=[ \t]*\\(.*\\)" line)
            (setq in-els t
                  line (match-string 1 line)))
          (when in-els
            (let ((pos 0))
              (while (string-match "\\(lispm[a-z0-9-]*\\)\\.el" line pos)
                (push (match-string 1 line) mods)
                (setq pos (match-end 0))))
            (unless (string-suffix-p "\\" (string-trim-right line))
              (setq in-els nil))))
        (forward-line 1))
      (nreverse mods))))

(defun lispm-boundaries--record-private-defs (form mod defs)
  "Record any `--' definitions inside FORM from MOD into hash table DEFS."
  (when (consp form)
    (let ((head (car form)))
      (cond
       ((and (eq head 'defvar) (= (length form) 2)) nil)
       ((memq head '(defun defmacro defsubst defvar defvar-local defconst
                      defcustom defalias defvaralias define-minor-mode
                      define-derived-mode cl-defun cl-defmacro cl-defmethod
                      cl-defgeneric))
        (let ((sym (cadr form)))
          (when (and (consp sym) (eq (car sym) 'quote))
            (setq sym (cadr sym)))
          (when (and (symbolp sym) (string-match-p "--" (symbol-name sym)))
            (cl-pushnew mod (gethash sym defs) :test #'equal))))
       ((eq head 'cl-defstruct)
        (let* ((spec (cadr form))
               (name (if (consp spec) (car spec) spec))
               (opts (and (consp spec) (cdr spec)))
               (conc (if (assq :conc-name opts)
                         (let ((c (cadr (assq :conc-name opts))))
                           (if c (format "%s" c) ""))
                       (concat (symbol-name name) "-"))))
          (when (and (symbolp name) (string-match-p "--" (symbol-name name)))
            (cl-pushnew mod (gethash name defs) :test #'equal))
          (dolist (opt '(:constructor :predicate :copier))
            (when-let* ((entry (assq opt opts))
                        (sym (cadr entry)))
              (when (and (symbolp sym) (string-match-p "--" (symbol-name sym)))
                (cl-pushnew mod (gethash sym defs) :test #'equal))))
          (dolist (slot (cddr form))
            (unless (stringp slot)
              (let* ((sname (if (consp slot) (car slot) slot))
                     (acc (intern (format "%s%s" conc sname))))
                (when (string-match-p "--" (symbol-name acc))
                  (cl-pushnew mod (gethash acc defs) :test #'equal)))))))
       ((memq head '(eval-when-compile eval-and-compile progn))
        (dolist (sub (cdr form))
          (lispm-boundaries--record-private-defs sub mod defs)))
       ((memq head '(when unless with-eval-after-load))
        (dolist (sub (cddr form))
          (lispm-boundaries--record-private-defs sub mod defs)))))))

(defun lispm-boundaries--collect-private-defs (lisp-dir disk-mods)
  "Collect private `--' definitions for DISK-MODS under LISP-DIR.
Return `(DEFS . DUPLICATE-ERRORS)'."
  (let ((defs (make-hash-table :test #'eq))
        (table (make-syntax-table emacs-lisp-mode-syntax-table))
        dup-errors)
    (modify-syntax-entry ?\; "<" table)
    (modify-syntax-entry ?\n ">" table)
    (dolist (mod disk-mods)
      (let ((file (expand-file-name (concat mod ".el") lisp-dir)))
        (with-temp-buffer
          (insert-file-contents file)
          (with-syntax-table table
            (goto-char (point-min))
            (condition-case nil
                (while (progn (skip-chars-forward " \t\n\r") (not (eobp)))
                  (lispm-boundaries--record-private-defs
                   (read (current-buffer)) mod defs))
              (end-of-file nil))))))
    (maphash (lambda (sym owners)
               (when (> (length owners) 1)
                 (push (format "Duplicate private definition: `%s' in multiple modules (%s)"
                               sym (string-join (sort (copy-sequence owners) #'string<) ", "))
                       dup-errors)))
             defs)
    (cons defs (nreverse dup-errors))))

(defun lispm-boundaries--scan-private-refs (file mod defs)
  "Return `(INTERNAL-LEAKS . EXTERNAL-LEAKS)' referenced in FILE (MOD).
INTERNAL-LEAKS is a sorted alist of `(SYM . OWNERS)' beyond DEFS;
EXTERNAL-LEAKS is a sorted list of external `lispm-ui--*' / `lispm-auth--*'
symbols referenced in FILE."
  (let ((table (make-syntax-table emacs-lisp-mode-syntax-table))
        leaks ext-leaks)
    (modify-syntax-entry ?\; "<" table)
    (modify-syntax-entry ?\n ">" table)
    (with-temp-buffer
      (insert-file-contents file)
      (with-syntax-table table
        (goto-char (point-min))
        (condition-case nil
            (cl-labels
                ((walk (form)
                   (cond
                    ((symbolp form)
                     (let ((name (symbol-name form)))
                       (when (string-match-p "--" name)
                         (when-let* ((owners (gethash form defs)))
                           (unless (or (member mod owners) (assq form leaks))
                             (push (cons form owners) leaks)))
                         (when (and (string-match-p lispm-boundaries-external-private-regexp name)
                                    (not (memq form ext-leaks)))
                           (push form ext-leaks)))))
                    ((consp form)
                     (let ((tail form))
                       (while (consp tail)
                         (walk (car tail))
                         (setq tail (cdr tail)))
                       (when tail (walk tail))))
                    ((vectorp form)
                     (dotimes (i (length form))
                       (walk (aref form i)))))))
              (while (progn (skip-chars-forward " \t\n\r") (not (eobp)))
                (walk (read (current-buffer)))))
          (end-of-file nil))))
    (cons (sort leaks (lambda (a b) (string< (symbol-name (car a)) (symbol-name (car b)))))
          (sort ext-leaks (lambda (a b) (string< (symbol-name a) (symbol-name b)))))))

(defun lispm-boundaries--scan-file (file)
  "Scan FILE and return a plist of :requires, :top-requires, :declares, and :upward."
  (let (requires top-requires declares upward-refs)
    (with-temp-buffer
      (insert-file-contents file)
      (let ((table (make-syntax-table emacs-lisp-mode-syntax-table)))
        (modify-syntax-entry ?\; "<" table)
        (modify-syntax-entry ?\n ">" table)
        (with-syntax-table table
          (goto-char (point-min))
          (condition-case nil
              (cl-labels
                  ((require-name (form)
                     (when (and (consp form)
                                (eq (car form) 'require)
                                (consp (cdr form))
                                (consp (cadr form))
                                (eq (car (cadr form)) 'quote)
                                (symbolp (cadr (cadr form))))
                       (symbol-name (cadr (cadr form)))))
                   (walk-load-time (form)
                     (when (consp form)
                       (let ((head (car form)))
                         (cond
                          ((when-let* ((req (require-name form)))
                             (push req top-requires)
                             t))
                          ((memq head '(quote function \` declare-function
                                        defgroup defface cl-defstruct define-error
                                        defun cl-defun defmacro cl-defmacro
                                        defsubst cl-defsubst lambda closure
                                        eval-when-compile with-eval-after-load
                                        define-derived-mode define-minor-mode
                                        define-globalized-minor-mode
                                        define-generic-mode ert-deftest
                                        cl-defmethod cl-defgeneric))
                           nil)
                          ((memq head '(defvar defvar-local defconst defcustom))
                           (when (>= (length form) 3)
                             (walk-load-time (nth 2 form))))
                          ((memq head '(setq setq-default))
                           (let ((rest (cdr form)))
                             (while (consp (cdr rest))
                               (walk-load-time (cadr rest))
                               (setq rest (cddr rest)))))
                          ((memq head '(let let* when-let when-let* if-let if-let*))
                           (when (listp (cadr form))
                             (dolist (binding (cadr form))
                               (when (consp binding)
                                 (dolist (expr (cdr binding)) (walk-load-time expr)))))
                           (dolist (sub (cddr form)) (walk-load-time sub)))
                          ((eq head 'condition-case)
                           (when (>= (length form) 3)
                             (walk-load-time (nth 2 form)))
                           (dolist (handler (nthcdr 3 form))
                             (when (consp handler)
                               (dolist (sub (cdr handler)) (walk-load-time sub)))))
                          ((eq head 'cond)
                           (dolist (clause (cdr form))
                             (when (consp clause)
                               (dolist (sub clause) (walk-load-time sub)))))
                          (t
                           (let ((tail (cdr form)))
                             (while (consp tail)
                               (walk-load-time (car tail))
                               (setq tail (cdr tail)))))))))
                   (walk (form)
                     (when (consp form)
                       (let ((head (car form)))
                         (cond
                          ((when-let* ((req (require-name form)))
                             (push req requires)
                             t))
                          ((and (eq head 'declare-function)
                                (>= (length form) 3)
                                (stringp (nth 2 form)))
                           (push (cons (nth 1 form) (nth 2 form)) declares)))
                         (let ((tail form))
                           (while (consp tail)
                             (walk (car tail))
                             (setq tail (cdr tail))))))))
                (while (progn (skip-chars-forward " \t\n\r") (not (eobp)))
                  (let ((form (read (current-buffer))))
                    (walk-load-time form)
                    (walk form))))
            (end-of-file nil))))
      ;; Scan code lines for disallowed lower-layer UI references outside comments.
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
              (pos 0))
          (unless (string-match-p "^[ \t]*;" line)
            (while (string-match
                    "\\_<\\(lispm-chat--[a-z0-9-]+\\|lispm-agents-roster-[a-z0-9-]+\\)\\_>"
                    line pos)
              (push (match-string 1 line) upward-refs)
              (setq pos (match-end 0)))))
        (forward-line 1)))
    (list :requires (delete-dups (nreverse requires))
          :top-requires (delete-dups (nreverse top-requires))
          :declares (delete-dups (nreverse declares))
          :upward (delete-dups (nreverse upward-refs)))))

(defun lispm-boundaries--find-cycles (mods edges)
  "Find all strongly connected components of size > 1 over MODS and EDGES."
  (let ((index 0)
        (indices (make-hash-table :test #'equal))
        (low (make-hash-table :test #'equal))
        (on-stack (make-hash-table :test #'equal))
        (stack nil)
        (sccs nil))
    (cl-labels
        ((strongconnect (v)
           (puthash v index indices)
           (puthash v index low)
           (cl-incf index)
           (push v stack)
           (puthash v t on-stack)
           (dolist (w (gethash v edges))
             (cond
              ((not (gethash w indices))
               (strongconnect w)
               (puthash v (min (gethash v low) (gethash w low)) low))
              ((gethash w on-stack)
               (puthash v (min (gethash v low) (gethash w indices)) low))))
           (when (eql (gethash v low) (gethash v indices))
             (let (comp done)
               (while (not done)
                 (let ((w (pop stack)))
                   (remhash w on-stack)
                   (push w comp)
                   (when (equal w v)
                     (setq done t))))
               (when (> (length comp) 1)
                 (push (sort comp #'string<) sccs))))))
      (dolist (v mods)
        (unless (gethash v indices)
          (strongconnect v))))
    (nreverse sccs)))

(defun lispm-boundaries--line-count (file)
  "Return the number of lines in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (count-lines (point-min) (point-max))))

(defun lispm-boundaries--collect-elisp-files (dir)
  "Return sorted regular `.el' files recursively under DIR, skipping lockfiles."
  (let (files)
    (dolist (entry (directory-files dir t "\\`[^.]"))
      (let ((name (file-name-nondirectory entry)))
        (cond
         ((file-symlink-p entry) nil)
         ((file-directory-p entry)
          (setq files (nconc (lispm-boundaries--collect-elisp-files entry) files)))
         ((and (file-regular-p entry)
               (string-suffix-p ".el" name)
               (not (string-prefix-p ".#" name)))
          (push entry files)))))
    (sort files #'string<)))

(defun lispm-boundaries--check-line-counts (root)
  "Return error strings for any `.el' file in `lisp/' or `test/' over limit."
  (let (errors)
    (dolist (subdir '("lisp" "test"))
      (let ((dir (expand-file-name subdir root)))
        (when (file-directory-p dir)
          (dolist (file (lispm-boundaries--collect-elisp-files dir))
            (let ((count (lispm-boundaries--line-count file)))
              (when (> count lispm-boundaries-max-lines)
                (push (format "File exceeds %d-line bound: %s (%d lines)"
                              lispm-boundaries-max-lines
                              (file-relative-name file root) count)
                      errors)))))))
    (nreverse errors)))

(defun lispm-check-boundaries-report (&optional root)
  "Check architecture layer boundaries under ROOT (default repo root).
Return plist (:ok BOOL :modules INT :errors LIST :cycles LIST)."
  (let* ((root (or root lispm-boundaries--root))
         (lisp-dir (expand-file-name "lisp" root))
         (layer-of (lispm-boundaries--layer-table))
         (els (lispm-boundaries--makefile-els root))
         (els-pos (make-hash-table :test #'equal))
         (disk-mods (mapcar (lambda (f) (file-name-sans-extension (file-name-nondirectory f)))
                            (sort (directory-files lisp-dir nil "\\`lispm.*\\.el\\'") #'string<)))
         (edges (make-hash-table :test #'equal))
         errors)
    (cl-loop for mod in els for i from 0 do (puthash mod i els-pos))
    ;; 1. Completeness against layer map and Makefile ELS.
    (dolist (mod disk-mods)
      (unless (gethash mod layer-of)
        (push (format "Missing layer assignment for lisp/%s.el" mod) errors))
      (unless (gethash mod els-pos)
        (push (format "Missing Makefile ELS entry for lisp/%s.el" mod) errors)))
    (maphash (lambda (mod _)
               (unless (member mod disk-mods)
                 (push (format "Stale layer assignment for non-existent lisp/%s.el" mod) errors)))
             layer-of)
    ;; 2. Collect private `--' definitions and detect duplicates across modules.
    (pcase-let* ((`(,private-defs . ,dup-errors)
                  (lispm-boundaries--collect-private-defs lisp-dir disk-mods)))
      (setq errors (nconc (nreverse dup-errors) errors))
      ;; 3. Scan files for require edges, declare-functions, upward refs, and private leaks.
      (dolist (mod disk-mods)
        (let* ((file (expand-file-name (concat mod ".el") lisp-dir))
               (scan (lispm-boundaries--scan-file file))
               (src-layer (gethash mod layer-of))
               (src-pos (gethash mod els-pos)))
          (dolist (req (plist-get scan :requires))
            (when (and (gethash req layer-of) (not (equal req mod)))
              (push req (gethash mod edges))
              (let ((dst-layer (gethash req layer-of))
                    (dst-pos (gethash req els-pos)))
                (when (and src-layer dst-layer (> dst-layer src-layer))
                  (push (format "Layer violation: %s (L%d) requires %s (L%d)"
                                mod src-layer req dst-layer)
                        errors))
                (when (and src-pos dst-pos (>= dst-pos src-pos))
                  (push (format "Backward require in Makefile ELS order: %s (%d) -> %s (%d)"
                                mod src-pos req dst-pos)
                        errors)))))
          (pcase-dolist (`(,sym . ,target) (plist-get scan :declares))
            (let ((dst (string-remove-prefix "ext:" (string-remove-suffix ".el" target))))
              (when (and (gethash dst layer-of) (not (equal dst mod)))
                (let ((dst-layer (gethash dst layer-of))
                      (dst-pos (gethash dst els-pos)))
                  (when (and src-layer dst-layer (> dst-layer src-layer))
                    (push (format "Upward declare-function: %s (L%d) declares `%s' from %s (L%d)"
                                  mod src-layer sym dst dst-layer)
                          errors))
                  (when (and src-pos dst-pos (>= dst-pos src-pos))
                    (push (format "Backward declare-function in ELS order: %s (%d) -> `%s' (%s %d)"
                                  mod src-pos sym dst dst-pos)
                          errors))))))
          (when (and src-layer (<= src-layer 1))
            (dolist (req (plist-get scan :top-requires))
              (when (lispm-boundaries--layer1-forbidden-gui-require-p req)
                (push (format "Layer %d GUI coupling: %s has load-time `(require '%s)'"
                              src-layer mod req)
                      errors))))
          (when (and src-layer (<= src-layer 2))
            (dolist (sym (plist-get scan :upward))
              (push (format "Upward UI reference in Layer %d (%s): %s" src-layer mod sym) errors)))
          (pcase-let* ((`(,internal-leaks . ,external-leaks)
                        (lispm-boundaries--scan-private-refs file mod private-defs)))
            (pcase-dolist (`(,sym . ,owners) internal-leaks)
              (push (format "Cross-module private reference: %s references `%s' (owned by %s)"
                            mod sym (string-join (sort (copy-sequence owners) #'string<) ", "))
                    errors))
            (dolist (sym external-leaks)
              (push (format "External private reference: %s references `%s'" mod sym)
                    errors))))))
    (setq errors (nconc (nreverse (lispm-boundaries--check-line-counts root)) errors))
    (let ((cycles (lispm-boundaries--find-cycles disk-mods edges)))
      (dolist (cycle cycles)
        (push (format "Require cycle detected: %s" (string-join cycle " <-> ")) errors))
      (list :ok (null errors)
            :modules (length disk-mods)
            :cycles cycles
            :errors (nreverse errors)))))

(defun lispm-check-boundaries-batch-and-exit ()
  "Verify layer boundaries and exit Emacs with status 0 or 1."
  (let* ((report (lispm-check-boundaries-report))
         (ok (plist-get report :ok))
         (mods (plist-get report :modules))
         (cycles (plist-get report :cycles))
         (errors (plist-get report :errors)))
    (if ok
        (progn
          (princ (format "check-layers: OK (%d modules, %d layers, 0 cycles, 0 private leaks, 0 violations)\n"
                         mods (length lispm-boundaries-layers)))
          (kill-emacs 0))
      (dolist (err errors)
        (princ (format "ERROR: %s\n" err) #'external-debugging-output))
      (princ (format "check-layers: FAILED (%d violations, %d cycles)\n"
                     (length errors) (length cycles))
             #'external-debugging-output)
      (kill-emacs 1))))

(provide 'check-boundaries)
;;; check-boundaries.el ends here
