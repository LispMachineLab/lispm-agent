;;; lispm-desktop-bundles.el --- Filesystem-based .lapp application bundles  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Phase 1 support for filesystem-based `.lapp' application bundles.
;;
;; A bundle is an ordinary host directory whose name ends in `.lapp'
;; containing a declarative manifest, `Info.eld' (preferred, read as
;; `lisp-data' without evaluation) or `Info.json' (compatibility).
;;
;; Discovery scans `lispm-desktop-bundle-directories' (by default
;; `~/.lispm/user/Applications/', matching the `~/.lispm/sys' and
;; `~/.lispm/user' split) without evaluating any bundle Lisp code.
;; Valid bundles are registered in the desktop's application registry
;; (`lispm-desktop-define-app') and listed in the Applications folder.
;; Bundle code is loaded lazily only when launched and only after
;; compatibility verification and explicit user trust approval.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(declare-function lispm-desktop-define-app "lispm-desktop-apps" (key &rest properties))
(declare-function lispm-desktop-remove-app "lispm-desktop-apps" (key))
(declare-function lispm-desktop-apps-activate "lispm-desktop-apps" (app))
(declare-function lispm-desktop-app-window-open-p "lispm-desktop-app-window" (id))
(declare-function lispm-desktop-finder-open-directory "lispm-desktop-finder" (directory))

;;;; Structured Conditions

(define-error 'lispm-desktop-bundle-error "Bundle error")
(define-error 'lispm-desktop-bundle-manifest-error
  "Bundle manifest error" 'lispm-desktop-bundle-error)
(define-error 'lispm-desktop-bundle-path-error
  "Bundle path error" 'lispm-desktop-bundle-error)
(define-error 'lispm-desktop-bundle-compat-error
  "Bundle compatibility error" 'lispm-desktop-bundle-error)
(define-error 'lispm-desktop-bundle-trust-error
  "Bundle trust error" 'lispm-desktop-bundle-error)

;;;; Configuration

(defgroup lispm-desktop-bundles nil
  "Filesystem-based `.lapp' application bundles."
  :group 'lispm-desktop
  :prefix "lispm-desktop-bundle-")

(defcustom lispm-desktop-bundle-directories
  (list (locate-user-emacs-file "Applications/"))
  "Directories scanned for `.lapp' application bundles.
Defaults to `Applications/' under `user-emacs-directory' (which is
`~/.lispm/user/Applications/' in the standard LispM layout)."
  :type '(repeat directory)
  :group 'lispm-desktop-bundles)

(defcustom lispm-desktop-bundle-data-root
  (locate-user-emacs-file "Application Support/")
  "Root directory for per-bundle persistent user data.
Each bundle's data directory is keyed by its stable identifier."
  :type 'directory
  :group 'lispm-desktop-bundles)

(defcustom lispm-desktop-bundle-trusted nil
  "Alist of trusted bundles as (IDENTIFIER . CANONICAL-ROOT).
Only bundles whose identifier and canonical directory match an entry
here run without prompting for user approval."
  :type '(alist :key-type string :value-type directory)
  :group 'lispm-desktop-bundles)

(defvar lispm-desktop-bundle-trust-prompt-function
  #'lispm-desktop-bundle--default-trust-prompt
  "Function called with a `lispm-desktop-bundle' to request user approval.
Must return non-nil to approve execution, or nil to refuse.")

(defconst lispm-desktop-bundle-supported-manifest-version 1
  "Highest supported `.lapp' manifest schema version.")

(defconst lispm-desktop-bundle-identifier-regexp
  "\\`[A-Za-z0-9][A-Za-z0-9._-]*\\'"
  "Regexp matching a valid reverse-DNS or slug bundle identifier.")

(defconst lispm-desktop-bundle--default-large-icon "applications-32"
  "Fallback 32px Finder icon name for `.lapp' bundles.")

;;;; Domain Model

(cl-defstruct (lispm-desktop-bundle
               (:constructor lispm-desktop-bundle--make)
               (:copier nil))
  "Immutable descriptor of a validated `.lapp' application bundle."
  (id nil :read-only t)
  (identifier nil :read-only t)
  (name nil :read-only t)
  (version nil :read-only t)
  (manifest-version nil :read-only t)
  (manifest-format nil :read-only t)
  (root nil :read-only t)
  (entrypoint nil :read-only t)
  (launcher nil :read-only t)
  (icon nil :read-only t)
  (description nil :read-only t)
  (license nil :read-only t)
  (file-extensions nil :read-only t)
  (min-emacs nil :read-only t)
  (platforms nil :read-only t)
  (data-dir nil :read-only t))

;;;; Runtime Registry State

(defvar lispm-desktop-bundles--registry nil
  "List of currently discovered and validated `lispm-desktop-bundle' structs.")

(defvar lispm-desktop-bundles--errors nil
  "Alist of (PATH . ERROR-MESSAGE) from the latest bundle discovery scan.")

(defvar lispm-desktop-bundles--registered-ids nil
  "List of `lispm-desktop-apps' keys currently owned by discovered bundles.")

(defvar lispm-desktop-bundles--loaded nil
  "Alist of (IDENTIFIER . CANONICAL-ROOT) loaded in this session.")

(defvar lispm-desktop-bundles-changed-hook nil
  "Hook run after `lispm-desktop-bundles-refresh' updates the registry.")

;;;; Semantic Predicates

(defun lispm-desktop-bundle-dir-p (path)
  "Return non-nil when PATH is a directory whose name ends in `.lapp'."
  (and (stringp path)
       (file-directory-p path)
       (string-suffix-p ".lapp" (directory-file-name path) t)))

(defun lispm-desktop-bundle-valid-identifier-p (identifier)
  "Return non-nil when IDENTIFIER is a valid bundle identifier string."
  (and (stringp identifier)
       (string-match-p lispm-desktop-bundle-identifier-regexp identifier)
       (not (string-match-p "\\.\\." identifier))
       t))

(defun lispm-desktop-bundle-relative-path-safe-p (rel)
  "Return non-nil when REL is a safe relative path without traversal."
  (and (stringp rel)
       (not (string-empty-p rel))
       (not (file-name-absolute-p rel))
       (not (string-search "\\" rel))
       (let ((parts (split-string rel "/" nil)))
         (not (or (member "" parts)
                  (member "." parts)
                  (member ".." parts))))))

(defun lispm-desktop-bundle-platform-compatible-p (bundle &optional platform)
  "Return non-nil when BUNDLE supports PLATFORM (defaults to `system-type')."
  (let ((allowed (lispm-desktop-bundle-platforms bundle))
        (target (or platform system-type)))
    (or (null allowed)
        (memq target allowed))))

(defun lispm-desktop-bundle-emacs-compatible-p (bundle &optional current-version)
  "Return non-nil when CURRENT-VERSION satisfies BUNDLE's minimum Emacs version."
  (let ((required (lispm-desktop-bundle-min-emacs bundle))
        (actual (or current-version emacs-version)))
    (or (null required)
        (version<= required actual))))

(defun lispm-desktop-bundle-compatible-p (bundle &optional platform current-version)
  "Return non-nil when BUNDLE is compatible with PLATFORM and CURRENT-VERSION."
  (and (lispm-desktop-bundle-platform-compatible-p bundle platform)
       (lispm-desktop-bundle-emacs-compatible-p bundle current-version)))

(defun lispm-desktop-bundle-trusted-p (bundle)
  "Return non-nil when BUNDLE's identifier and canonical root are trusted."
  (let* ((id (lispm-desktop-bundle-identifier bundle))
         (root (file-name-as-directory (lispm-desktop-bundle-root bundle)))
         (entry (assoc id lispm-desktop-bundle-trusted #'equal)))
    (and entry
         (stringp (cdr entry))
         (equal (file-name-as-directory (file-truename (cdr entry))) root))))

(defun lispm-desktop-bundle-loaded-p (bundle)
  "Return non-nil when BUNDLE's entrypoint at its canonical root is loaded."
  (let ((key (cons (lispm-desktop-bundle-identifier bundle)
                   (file-name-as-directory (lispm-desktop-bundle-root bundle)))))
    (and (member key lispm-desktop-bundles--loaded) t)))

;;;; Pure Manifest Parsing and Validation

(defun lispm-desktop-bundle--parse-min-emacs (spec)
  "Extract a bare version string from Emacs constraint SPEC, or nil.
Accepts nil, \"30.1\", or \">=30.1\".  Signals a manifest error otherwise."
  (cond
   ((null spec) nil)
   ((not (stringp spec))
    (signal 'lispm-desktop-bundle-manifest-error
            (list "runtime.emacs must be a string" spec)))
   (t
    (let ((trimmed (string-trim spec)))
      (save-match-data
        (if (string-match "\\`\\(?:>=\\)?\\([0-9]+\\(?:\\.[0-9]+\\)*\\)\\'" trimmed)
            (match-string 1 trimmed)
          (signal 'lispm-desktop-bundle-manifest-error
                  (list "Unsupported runtime.emacs constraint" spec))))))))

(defun lispm-desktop-bundle--parse-platforms (platforms)
  "Normalize PLATFORMS to a list of platform symbols, or nil."
  (cond
   ((null platforms) nil)
   ((not (proper-list-p platforms))
    (signal 'lispm-desktop-bundle-manifest-error
            (list "platforms must be a proper list" platforms)))
   (t
    (mapcar (lambda (entry)
              (cond
               ((and (symbolp entry) (not (null entry)) (not (keywordp entry)))
                entry)
               ((and (stringp entry) (not (string-empty-p (string-trim entry))))
                (intern (string-trim entry)))
               (t
                (signal 'lispm-desktop-bundle-manifest-error
                        (list "Invalid platform entry" entry)))))
            platforms))))

(defun lispm-desktop-bundle--parse-extensions (extensions)
  "Normalize EXTENSIONS to a list of lowercase extension strings, or nil."
  (cond
   ((null extensions) nil)
   ((not (proper-list-p extensions))
    (signal 'lispm-desktop-bundle-manifest-error
            (list "file-extensions must be a proper list" extensions)))
   (t
    (mapcar (lambda (ext)
              (unless (and (stringp ext) (not (string-empty-p (string-trim ext))))
                (signal 'lispm-desktop-bundle-manifest-error
                        (list "Invalid file extension entry" ext)))
              (let ((norm (downcase (string-remove-prefix "." (string-trim ext)))))
                (when (or (string-empty-p norm)
                          (string-match-p "[/\\\\]" norm))
                  (signal 'lispm-desktop-bundle-manifest-error
                          (list "Invalid file extension entry" ext)))
                norm))
            extensions))))

(defun lispm-desktop-bundle--parse-launcher (launcher)
  "Validate and convert LAUNCHER to a command symbol."
  (cond
   ((and (symbolp launcher) (not (null launcher)) (not (keywordp launcher)))
    launcher)
   ((and (stringp launcher) (not (string-empty-p (string-trim launcher))))
    (intern (string-trim launcher)))
   (t
    (signal 'lispm-desktop-bundle-manifest-error
            (list "launcher must be a non-empty symbol or string" launcher)))))

(defun lispm-desktop-bundle--require-nonempty-string (field value)
  "Return VALUE when it is a non-empty string, else signal for FIELD."
  (if (and (stringp value) (not (string-empty-p (string-trim value))))
      (string-trim value)
    (signal 'lispm-desktop-bundle-manifest-error
            (list (format "%s must be a non-empty string" field) value))))

(defun lispm-desktop-bundle--json-object-p (value)
  "Return non-nil when VALUE is a parsed JSON object alist."
  (and (proper-list-p value)
       (seq-every-p (lambda (cell) (and (consp cell) (symbolp (car cell)))) value)))

(defun lispm-desktop-bundle--normalize-json-alist (alist)
  "Normalize a parsed `Info.json' ALIST into canonical manifest plist form."
  (unless (lispm-desktop-bundle--json-object-p alist)
    (signal 'lispm-desktop-bundle-manifest-error
            (list "Info.json must be a JSON object")))
  (let* ((has-runtime (assq 'runtime alist))
         (runtime (cdr has-runtime)))
    (when (and has-runtime runtime (not (lispm-desktop-bundle--json-object-p runtime)))
      (signal 'lispm-desktop-bundle-manifest-error
              (list "runtime in Info.json must be a JSON object" runtime)))
    (let ((emacs-req (and runtime (alist-get 'emacs runtime))))
      (list :manifest-version (alist-get 'manifest_version alist)
            :name (alist-get 'name alist)
            :identifier (alist-get 'identifier alist)
            :version (alist-get 'version alist)
            :entrypoint (alist-get 'entrypoint alist)
            :launcher (alist-get 'launcher alist)
            :icon (alist-get 'icon alist)
            :description (alist-get 'description alist)
            :license (alist-get 'license alist)
            :file-extensions (alist-get 'file_extensions alist)
            :runtime (when emacs-req (list :emacs emacs-req))
            :platforms (alist-get 'platforms alist)))))

(defun lispm-desktop-bundle--plist-p (form)
  "Return non-nil when FORM is an even-length proper plist with keyword keys."
  (and (proper-list-p form)
       (cl-evenp (length form))
       (let ((cursor form)
             (ok t))
         (while (and ok cursor)
           (unless (keywordp (car cursor))
             (setq ok nil))
           (setq cursor (cddr cursor)))
         ok)))

(defun lispm-desktop-bundle--read-eld-file (file)
  "Read a single `lisp-data' plist from FILE without evaluating code."
  (with-temp-buffer
    (let ((read-circle nil))
      (condition-case err
          (progn
            (insert-file-contents file)
            (goto-char (point-min))
            (let ((form (read (current-buffer))))
              (with-syntax-table emacs-lisp-mode-syntax-table
                (forward-comment (point-max)))
              (unless (eobp)
                (signal 'lispm-desktop-bundle-manifest-error
                        (list "Unexpected trailing forms in Info.eld" file)))
              (unless (and form (lispm-desktop-bundle--plist-p form))
                (signal 'lispm-desktop-bundle-manifest-error
                        (list "Info.eld must contain a keyword property list" file)))
              form))
        (lispm-desktop-bundle-error (signal (car err) (cdr err)))
        (error (signal 'lispm-desktop-bundle-manifest-error
                       (list (format "Failed to read Info.eld: %s"
                                     (error-message-string err))
                             file)))))))

(defun lispm-desktop-bundle--read-json-file (file)
  "Read and normalize a JSON manifest from FILE without evaluating code."
  (with-temp-buffer
    (condition-case err
        (progn
          (insert-file-contents file)
          (goto-char (point-min))
          (lispm-desktop-bundle--normalize-json-alist
           (json-parse-buffer :object-type 'alist
                              :array-type 'list
                              :null-object nil
                              :false-object nil)))
      (lispm-desktop-bundle-error (signal (car err) (cdr err)))
      (error (signal 'lispm-desktop-bundle-manifest-error
                     (list (format "Failed to parse Info.json: %s"
                                   (error-message-string err))
                           file))))))

(defun lispm-desktop-bundle--resolve-contained-path (root rel field)
  "Resolve relative path REL for FIELD inside canonical bundle ROOT.
Signals `lispm-desktop-bundle-path-error' if REL escapes ROOT or is not
a regular file."
  (unless (lispm-desktop-bundle-relative-path-safe-p rel)
    (signal 'lispm-desktop-bundle-path-error
            (list (format "Unsafe relative path for %s" field) rel)))
  (let* ((true-root (file-name-as-directory (file-truename root)))
         (candidate (expand-file-name rel true-root)))
    (unless (file-exists-p candidate)
      (signal 'lispm-desktop-bundle-path-error
              (list (format "Missing file for %s" field) rel)))
    (let ((true-target (file-truename candidate)))
      (unless (and (file-in-directory-p true-target true-root)
                   (file-regular-p true-target))
        (signal 'lispm-desktop-bundle-path-error
                (list (format "Path for %s escapes bundle or is not a regular file" field)
                      rel)))
      true-target)))

(defun lispm-desktop-bundle-data-directory (identifier)
  "Return the persistent data directory path for bundle IDENTIFIER."
  (unless (lispm-desktop-bundle-valid-identifier-p identifier)
    (signal 'lispm-desktop-bundle-manifest-error
            (list "Invalid bundle identifier" identifier)))
  (file-name-as-directory
   (expand-file-name identifier (expand-file-name lispm-desktop-bundle-data-root))))

(defun lispm-desktop-bundle--validate-manifest (plist root format)
  "Validate manifest PLIST for bundle directory ROOT with FORMAT.
Returns a `lispm-desktop-bundle' struct or signals a structured error."
  (let ((mver (plist-get plist :manifest-version)))
    (unless (eql mver lispm-desktop-bundle-supported-manifest-version)
      (signal 'lispm-desktop-bundle-manifest-error
              (list "Unsupported manifest_version" mver)))
    (let* ((name (lispm-desktop-bundle--require-nonempty-string
                  "name" (plist-get plist :name)))
           (identifier (lispm-desktop-bundle--require-nonempty-string
                        "identifier" (plist-get plist :identifier)))
           (version (lispm-desktop-bundle--require-nonempty-string
                     "version" (plist-get plist :version)))
           (entry-rel (lispm-desktop-bundle--require-nonempty-string
                       "entrypoint" (plist-get plist :entrypoint)))
           (launcher (lispm-desktop-bundle--parse-launcher
                      (plist-get plist :launcher)))
           (icon-rel (plist-get plist :icon))
           (description (plist-get plist :description))
           (license (plist-get plist :license))
           (extensions (lispm-desktop-bundle--parse-extensions
                        (plist-get plist :file-extensions)))
           (runtime (plist-get plist :runtime))
           (min-emacs (progn
                        (when (and runtime (not (lispm-desktop-bundle--plist-p runtime)))
                          (signal 'lispm-desktop-bundle-manifest-error
                                  (list "runtime must be a keyword plist" runtime)))
                        (lispm-desktop-bundle--parse-min-emacs
                         (plist-get runtime :emacs))))
           (platforms (lispm-desktop-bundle--parse-platforms
                       (plist-get plist :platforms)))
           (true-root (file-name-as-directory (file-truename root))))
      (unless (lispm-desktop-bundle-valid-identifier-p identifier)
        (signal 'lispm-desktop-bundle-manifest-error
                (list "Invalid bundle identifier" identifier)))
      (when (and description (not (stringp description)))
        (signal 'lispm-desktop-bundle-manifest-error
                (list "description must be a string" description)))
      (when (and license (not (stringp license)))
        (signal 'lispm-desktop-bundle-manifest-error
                (list "license must be a string" license)))
      (lispm-desktop-bundle--resolve-contained-path true-root entry-rel "entrypoint")
      (when icon-rel
        (lispm-desktop-bundle--resolve-contained-path true-root icon-rel "icon"))
      (lispm-desktop-bundle--make
       :id (intern (concat "bundle:" identifier))
       :identifier identifier
       :name name
       :version version
       :manifest-version mver
       :manifest-format format
       :root true-root
       :entrypoint entry-rel
       :launcher launcher
       :icon icon-rel
       :description description
       :license license
       :file-extensions extensions
       :min-emacs min-emacs
       :platforms platforms
       :data-dir (lispm-desktop-bundle-data-directory identifier)))))

(defun lispm-desktop-bundle-read (bundle-dir)
  "Read and validate the `.lapp' bundle at BUNDLE-DIR without executing code.
Prefers `Info.eld' over `Info.json'.  Returns a `lispm-desktop-bundle'."
  (unless (lispm-desktop-bundle-dir-p bundle-dir)
    (signal 'lispm-desktop-bundle-path-error
            (list "Not a .lapp bundle directory" bundle-dir)))
  (let* ((root (file-name-as-directory (file-truename bundle-dir)))
         (eld-file (expand-file-name "Info.eld" root))
         (json-file (expand-file-name "Info.json" root)))
    (cond
     ((or (file-exists-p eld-file) (file-symlink-p eld-file))
      (let ((safe-eld (lispm-desktop-bundle--resolve-contained-path
                       root "Info.eld" "manifest")))
        (lispm-desktop-bundle--validate-manifest
         (lispm-desktop-bundle--read-eld-file safe-eld) root 'eld)))
     ((or (file-exists-p json-file) (file-symlink-p json-file))
      (let ((safe-json (lispm-desktop-bundle--resolve-contained-path
                        root "Info.json" "manifest")))
        (lispm-desktop-bundle--validate-manifest
         (lispm-desktop-bundle--read-json-file safe-json) root 'json)))
     (t
      (signal 'lispm-desktop-bundle-manifest-error
              (list "Bundle contains neither Info.eld nor Info.json" root))))))

;;;; Discovery and Registry

(defun lispm-desktop-bundle--scan-directory (directory)
  "Return sorted `.lapp' candidate directories directly inside DIRECTORY."
  (let ((expanded (expand-file-name directory))
        (case-fold-search t))
    (when (file-directory-p expanded)
      (condition-case nil
          (seq-filter #'lispm-desktop-bundle-dir-p
                      (directory-files expanded t "\\.lapp\\'"))
        (file-error nil)))))

(defun lispm-desktop-bundle-discover (&optional directories)
  "Discover and validate `.lapp' bundles in DIRECTORIES without evaluating code.
DIRECTORIES defaults to `lispm-desktop-bundle-directories'.
Returns a plist `(:bundles LIST :errors ALIST)' where LIST holds unique
valid `lispm-desktop-bundle' structs and ALIST maps failed paths to
human-readable error strings."
  (let ((dirs (or directories lispm-desktop-bundle-directories))
        (seen (make-hash-table :test #'equal))
        (bundles nil)
        (errors nil))
    (dolist (dir dirs)
      (dolist (candidate (lispm-desktop-bundle--scan-directory dir))
        (condition-case err
            (let* ((bundle (lispm-desktop-bundle-read candidate))
                   (id (lispm-desktop-bundle-identifier bundle))
                   (norm-id (downcase id)))
              (if (gethash norm-id seen)
                  (push (cons candidate
                              (format "Duplicate bundle identifier %s (already provided by %s)"
                                      id (gethash norm-id seen)))
                        errors)
                (puthash norm-id (lispm-desktop-bundle-root bundle) seen)
                (push bundle bundles)))
          (lispm-desktop-bundle-error
           (push (cons candidate (error-message-string err)) errors)))))
    (list :bundles (nreverse bundles)
          :errors (nreverse errors))))

(defun lispm-desktop-bundles-list ()
  "Return a fresh copy of the currently registered bundles."
  (copy-sequence lispm-desktop-bundles--registry))

(defun lispm-desktop-bundles-errors ()
  "Return a fresh copy of errors from the latest bundle discovery."
  (copy-sequence lispm-desktop-bundles--errors))

(defun lispm-desktop-bundle-find (identifier)
  "Find a registered bundle by string IDENTIFIER or desktop app symbol."
  (seq-find (lambda (bundle)
              (if (symbolp identifier)
                  (eq (lispm-desktop-bundle-id bundle) identifier)
                (equal (lispm-desktop-bundle-identifier bundle) identifier)))
            lispm-desktop-bundles--registry))

;;;; Trust and Launching

(defun lispm-desktop-bundle--default-trust-prompt (bundle)
  "Prompt the user to trust and run BUNDLE."
  (yes-or-no-p
   (format "Trust and launch LispM bundle \"%s\" (%s v%s) from %s? "
           (lispm-desktop-bundle-name bundle)
           (lispm-desktop-bundle-identifier bundle)
           (lispm-desktop-bundle-version bundle)
           (lispm-desktop-bundle-root bundle))))

(defun lispm-desktop-bundle-trust (bundle &optional persist)
  "Mark BUNDLE as trusted for its canonical root.
When PERSIST is non-nil and not in batch mode, save the choice via Customize."
  (let* ((id (lispm-desktop-bundle-identifier bundle))
         (root (file-name-as-directory (lispm-desktop-bundle-root bundle)))
         (updated (cons (cons id root)
                        (seq-remove (lambda (pair) (equal (car pair) id))
                                    lispm-desktop-bundle-trusted))))
    (setq lispm-desktop-bundle-trusted updated)
    (when (and persist (not noninteractive))
      (let ((inhibit-message t))
        (customize-save-variable 'lispm-desktop-bundle-trusted updated)))
    t))

(defun lispm-desktop-bundle-untrust (identifier &optional persist)
  "Remove IDENTIFIER from `lispm-desktop-bundle-trusted'.
When PERSIST is non-nil and not in batch mode, save the choice via Customize."
  (let ((updated (seq-remove (lambda (pair) (equal (car pair) identifier))
                             lispm-desktop-bundle-trusted)))
    (setq lispm-desktop-bundle-trusted updated)
    (when (and persist (not noninteractive))
      (let ((inhibit-message t))
        (customize-save-variable 'lispm-desktop-bundle-trusted updated)))
    t))

(defun lispm-desktop-bundle--ensure-compatible (bundle)
  "Verify BUNDLE is compatible with this platform and Emacs version."
  (unless (lispm-desktop-bundle-platform-compatible-p bundle)
    (signal 'lispm-desktop-bundle-compat-error
            (list (format "Bundle %s does not support platform %s"
                          (lispm-desktop-bundle-identifier bundle)
                          system-type))))
  (unless (lispm-desktop-bundle-emacs-compatible-p bundle)
    (signal 'lispm-desktop-bundle-compat-error
            (list (format "Bundle %s requires Emacs >= %s (running %s)"
                          (lispm-desktop-bundle-identifier bundle)
                          (lispm-desktop-bundle-min-emacs bundle)
                          emacs-version)))))

(defun lispm-desktop-bundle--ensure-trusted (bundle)
  "Ensure BUNDLE is trusted, prompting if necessary."
  (unless (lispm-desktop-bundle-trusted-p bundle)
    (unless (funcall lispm-desktop-bundle-trust-prompt-function bundle)
      (signal 'lispm-desktop-bundle-trust-error
              (list (format "User declined to trust bundle %s"
                            (lispm-desktop-bundle-identifier bundle)))))
    (lispm-desktop-bundle-trust bundle t)))

(defun lispm-desktop-bundle-launch (bundle-or-id)
  "Validate, authorize, load (once), and invoke BUNDLE-OR-ID.
BUNDLE-OR-ID may be a `lispm-desktop-bundle' struct, an identifier string,
or a registered bundle app key symbol."
  (interactive
   (list (completing-read
          "Launch bundle: "
          (mapcar #'lispm-desktop-bundle-identifier lispm-desktop-bundles--registry)
          nil t)))
  (let ((bundle (if (lispm-desktop-bundle-p bundle-or-id)
                    bundle-or-id
                  (or (lispm-desktop-bundle-find bundle-or-id)
                      (signal 'lispm-desktop-bundle-error
                              (list "Unknown bundle" bundle-or-id))))))
    (lispm-desktop-bundle--ensure-compatible bundle)
    (lispm-desktop-bundle--ensure-trusted bundle)
    (let* ((id (lispm-desktop-bundle-identifier bundle))
           (root (file-name-as-directory (lispm-desktop-bundle-root bundle)))
           (entry (lispm-desktop-bundle--resolve-contained-path
                   root
                   (lispm-desktop-bundle-entrypoint bundle)
                   "entrypoint"))
           (launcher (lispm-desktop-bundle-launcher bundle)))
      (unless (lispm-desktop-bundle-loaded-p bundle)
        (load entry nil t t)
        (push (cons id root) lispm-desktop-bundles--loaded))
      (unless (fboundp launcher)
        (signal 'lispm-desktop-bundle-error
                (list (format "Bundle %s did not define launcher `%s'" id launcher))))
      (if (commandp launcher)
          (call-interactively launcher)
        (funcall launcher)))))

;;;; Desktop Integration

(defun lispm-desktop-bundle--icon-spec (bundle &optional large)
  "Return the desktop icon specification for BUNDLE.
Uses the bundle's resolved icon file when present, falling back to
the desktop's standard application icon name (32px when LARGE is non-nil)."
  (or (when-let* ((rel (lispm-desktop-bundle-icon bundle)))
        (condition-case nil
            (lispm-desktop-bundle--resolve-contained-path
             (lispm-desktop-bundle-root bundle) rel "icon")
          (lispm-desktop-bundle-path-error nil)))
      (if large "applications-32" "lispm")))

(defun lispm-desktop-bundle--register-app (bundle)
  "Register BUNDLE in `lispm-desktop-apps' without loading its code."
  (when (fboundp 'lispm-desktop-define-app)
    (let ((app-key (lispm-desktop-bundle-id bundle))
          (id (lispm-desktop-bundle-identifier bundle)))
      (lispm-desktop-define-app
       app-key
       :name (lispm-desktop-bundle-name bundle)
       :icon (lispm-desktop-bundle--icon-spec bundle nil)
       :large-icon (lispm-desktop-bundle--icon-spec bundle t)
       :description (or (lispm-desktop-bundle-description bundle)
                        (format "%s (%s)" id (lispm-desktop-bundle-version bundle)))
       :bundle t
       :bundle-identifier id
       :bundle-root (lispm-desktop-bundle-root bundle)
       :activate (lambda () (lispm-desktop-bundle-launch id))
       :visible (lambda ()
                  (and (fboundp 'lispm-desktop-app-window-open-p)
                       (lispm-desktop-app-window-open-p app-key)))
       :listed-while-open t))))

(defun lispm-desktop-bundles-refresh (&optional directories)
  "Rescan DIRECTORIES and synchronize discovered bundles with the desktop.
Returns the list of discovered valid `lispm-desktop-bundle' structs."
  (interactive)
  (let* ((result (lispm-desktop-bundle-discover directories))
         (bundles (plist-get result :bundles))
         (errors (plist-get result :errors))
         (new-ids (mapcar #'lispm-desktop-bundle-id bundles)))
    (when (fboundp 'lispm-desktop-remove-app)
      (dolist (old-id lispm-desktop-bundles--registered-ids)
        (unless (memq old-id new-ids)
          (lispm-desktop-remove-app old-id))))
    (setq lispm-desktop-bundles--registry bundles
          lispm-desktop-bundles--errors errors
          lispm-desktop-bundles--registered-ids new-ids)
    (dolist (bundle bundles)
      (lispm-desktop-bundle--register-app bundle))
    (run-hooks 'lispm-desktop-bundles-changed-hook)
    (copy-sequence bundles)))

(defun lispm-desktop-bundles-folder-items ()
  "Return Applications folder entries for discovered `.lapp' bundles."
  (mapcar (lambda (bundle)
            (let ((app-key (lispm-desktop-bundle-id bundle))
                  (id (lispm-desktop-bundle-identifier bundle)))
              (list (lispm-desktop-bundle-name bundle)
                    (lispm-desktop-bundle--icon-spec bundle t)
                    (lambda ()
                      (if (fboundp 'lispm-desktop-apps-activate)
                          (lispm-desktop-apps-activate app-key)
                        (lispm-desktop-bundle-launch id)))
                    (lambda () (lispm-desktop-bundle-uninstall id))
                    app-key)))
          lispm-desktop-bundles--registry))

(defun lispm-desktop-bundles-menu-items ()
  "Return λ-menu Applications items for discovered `.lapp' bundles."
  (mapcar (lambda (bundle)
            (let ((app-key (lispm-desktop-bundle-id bundle))
                  (id (lispm-desktop-bundle-identifier bundle)))
              (list :label (lispm-desktop-bundle-name bundle)
                    :action (lambda ()
                              (if (fboundp 'lispm-desktop-apps-activate)
                                  (lispm-desktop-apps-activate app-key)
                                (lispm-desktop-bundle-launch id))))))
          lispm-desktop-bundles--registry))

(defun lispm-desktop-bundle-for-file (file)
  "Return the first compatible registered bundle associated with FILE, or nil."
  (when-let* ((ext (file-name-extension file))
              (norm (downcase ext)))
    (seq-find (lambda (bundle)
                (and (lispm-desktop-bundle-compatible-p bundle)
                     (member norm (lispm-desktop-bundle-file-extensions bundle))))
              lispm-desktop-bundles--registry)))

;;;; Lifecycle Management (Install, Update, Uninstall, Inspect)

(defun lispm-desktop-bundle--resolve-arg (bundle-or-id)
  "Resolve BUNDLE-OR-ID to a `lispm-desktop-bundle' struct or signal an error."
  (cond
   ((lispm-desktop-bundle-p bundle-or-id) bundle-or-id)
   ((and (stringp bundle-or-id) (lispm-desktop-bundle-dir-p bundle-or-id))
    (lispm-desktop-bundle-read bundle-or-id))
   (t
    (or (lispm-desktop-bundle-find bundle-or-id)
        (signal 'lispm-desktop-bundle-error
                (list "Unknown bundle" bundle-or-id))))))

(defun lispm-desktop-bundle--managed-p (bundle)
  "Return non-nil when BUNDLE resides inside a configured bundle directory."
  (let ((true-root (file-name-as-directory (file-truename (lispm-desktop-bundle-root bundle)))))
    (seq-some (lambda (dir)
                (let ((expanded (expand-file-name dir)))
                  (and (file-directory-p expanded)
                       (file-in-directory-p true-root (file-truename expanded)))))
              lispm-desktop-bundle-directories)))

(defun lispm-desktop-bundle--assert-tree-confined (root)
  "Verify every entry under ROOT stays confined inside canonical ROOT."
  (let ((true-root (file-name-as-directory (file-truename root)))
        (stack (list (directory-file-name (file-truename root)))))
    (while stack
      (let ((current (pop stack)))
        (dolist (entry (directory-files current t "\\`[^.]\\|\\`\\.[^.]"))
          (when (file-symlink-p entry)
            (let ((target (file-truename entry)))
              (unless (and (file-exists-p target)
                           (file-in-directory-p target true-root))
                (signal 'lispm-desktop-bundle-path-error
                        (list "Bundle contains symlink escaping bundle root" entry)))))
          (when (and (not (file-symlink-p entry)) (file-directory-p entry))
            (push entry stack)))))))

(defun lispm-desktop-bundle--stage-copy (source-root dest-dir bundle-name)
  "Stage a validated copy of SOURCE-ROOT named BUNDLE-NAME under DEST-DIR.
Returns a cons (STAGE-DIR . STAGED-BUNDLE-PATH)."
  (let* ((stage-dir (make-temp-file (expand-file-name ".lapp-stage-" dest-dir) t))
         (staged-path (expand-file-name bundle-name stage-dir))
         (ok nil))
    (unwind-protect
        (progn
          (copy-directory source-root staged-path nil t nil)
          (lispm-desktop-bundle-read staged-path)
          (setq ok t)
          (cons stage-dir staged-path))
      (unless ok
        (when (file-exists-p stage-dir)
          (delete-directory stage-dir t))))))

(defun lispm-desktop-bundle-install (source-dir &optional target-dir replace)
  "Validate and install the `.lapp' bundle at SOURCE-DIR into TARGET-DIR.
TARGET-DIR defaults to the first entry in `lispm-desktop-bundle-directories'.
When REPLACE is non-nil, update an existing installation atomically while
preserving its persistent user data.  Returns a plist with `:bundle',
`:updated', and `:restart-required'."
  (interactive
   (list (read-directory-name "Install .lapp bundle: " nil nil t)
         nil
         current-prefix-arg))
  (let* ((source-bundle (lispm-desktop-bundle-read source-dir))
         (source-root (directory-file-name (lispm-desktop-bundle-root source-bundle)))
         (id (lispm-desktop-bundle-identifier source-bundle))
         (dest-dir (file-name-as-directory
                    (expand-file-name (or target-dir
                                          (car lispm-desktop-bundle-directories)))))
         (bundle-name (file-name-nondirectory source-root))
         (target-path (expand-file-name bundle-name dest-dir))
         (existing (or (lispm-desktop-bundle-find id)
                       (and (file-exists-p target-path)
                            (lispm-desktop-bundle-dir-p target-path)
                            (lispm-desktop-bundle-read target-path))))
         (old-root (and existing (directory-file-name (lispm-desktop-bundle-root existing))))
         (was-loaded (and existing (lispm-desktop-bundle-loaded-p existing))))
    (lispm-desktop-bundle--assert-tree-confined source-root)
    (make-directory dest-dir t)
    (when (and old-root (equal (file-truename source-root) (file-truename old-root)))
      (signal 'lispm-desktop-bundle-error
              (list "Source bundle is already at target location" source-root)))
    (when (and existing (not replace))
      (signal 'lispm-desktop-bundle-error
              (list (format "Bundle %s is already installed" id) old-root)))
    (pcase-let* ((`(,stage-dir . ,staged-path)
                  (lispm-desktop-bundle--stage-copy source-root dest-dir bundle-name))
                 (backup-dir nil)
                 (backup-path nil)
                 (swapped nil))
      (unwind-protect
          (progn
            (when (and old-root (file-exists-p old-root))
              (setq backup-dir (make-temp-file (expand-file-name ".lapp-backup-" dest-dir) t)
                    backup-path (expand-file-name (file-name-nondirectory old-root) backup-dir))
              (rename-file old-root backup-path))
            (rename-file staged-path target-path)
            (setq swapped t))
        (when (and (not swapped) backup-path (file-exists-p backup-path)
                   old-root (not (file-exists-p old-root)))
          (rename-file backup-path old-root))
        (when (and backup-dir (file-exists-p backup-dir))
          (delete-directory backup-dir t))
        (when (and stage-dir (file-exists-p stage-dir))
          (delete-directory stage-dir t)))
      (lispm-desktop-bundles-refresh)
      (list :bundle (lispm-desktop-bundle-read target-path)
            :updated (and existing t)
            :restart-required (and was-loaded t)))))

(defun lispm-desktop-bundle-uninstall (bundle-or-id &optional delete-data)
  "Uninstall BUNDLE-OR-ID from its managed Applications directory.
Preserves persistent user data unless DELETE-DATA is non-nil.
Returns a plist with `:identifier', `:deleted-data', and `:restart-required'."
  (interactive
   (list (completing-read
          "Uninstall bundle: "
          (mapcar #'lispm-desktop-bundle-identifier lispm-desktop-bundles--registry)
          nil t)
         current-prefix-arg))
  (let* ((bundle (lispm-desktop-bundle--resolve-arg bundle-or-id))
         (id (lispm-desktop-bundle-identifier bundle))
         (root (directory-file-name (lispm-desktop-bundle-root bundle)))
         (data-dir (lispm-desktop-bundle-data-dir bundle))
         (was-loaded (lispm-desktop-bundle-loaded-p bundle))
         (deleted-data nil))
    (unless (lispm-desktop-bundle--managed-p bundle)
      (signal 'lispm-desktop-bundle-path-error
              (list "Refusing to uninstall bundle outside configured directories" root)))
    (when (file-exists-p root)
      (delete-directory root t))
    (lispm-desktop-bundle-untrust id t)
    (when (and delete-data (file-exists-p data-dir))
      (delete-directory data-dir t)
      (setq deleted-data t))
    (lispm-desktop-bundles-refresh)
    (list :identifier id
          :deleted-data deleted-data
          :restart-required (and was-loaded t))))

(defun lispm-desktop-bundle-info (bundle-or-id)
  "Return a structured inspection plist for BUNDLE-OR-ID."
  (let ((bundle (lispm-desktop-bundle--resolve-arg bundle-or-id)))
    (list :name (lispm-desktop-bundle-name bundle)
          :identifier (lispm-desktop-bundle-identifier bundle)
          :version (lispm-desktop-bundle-version bundle)
          :format (lispm-desktop-bundle-manifest-format bundle)
          :license (lispm-desktop-bundle-license bundle)
          :description (lispm-desktop-bundle-description bundle)
          :root (lispm-desktop-bundle-root bundle)
          :data-dir (lispm-desktop-bundle-data-dir bundle)
          :entrypoint (lispm-desktop-bundle-entrypoint bundle)
          :launcher (lispm-desktop-bundle-launcher bundle)
          :platforms (lispm-desktop-bundle-platforms bundle)
          :min-emacs (lispm-desktop-bundle-min-emacs bundle)
          :file-extensions (lispm-desktop-bundle-file-extensions bundle)
          :compatible (and (lispm-desktop-bundle-compatible-p bundle) t)
          :trusted (and (lispm-desktop-bundle-trusted-p bundle) t)
          :loaded (and (lispm-desktop-bundle-loaded-p bundle) t)
          :managed (and (lispm-desktop-bundle--managed-p bundle) t))))

(defun lispm-desktop-bundle-show-info (bundle-or-id)
  "Display a Get Info buffer for BUNDLE-OR-ID."
  (interactive
   (list (completing-read
          "Bundle info: "
          (mapcar #'lispm-desktop-bundle-identifier lispm-desktop-bundles--registry)
          nil t)))
  (let ((info (lispm-desktop-bundle-info bundle-or-id))
        (buf (get-buffer-create "*LispM Bundle Info*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%s (%s)\n\n" (plist-get info :name) (plist-get info :version)))
        (dolist (row `(("Identifier" . ,(plist-get info :identifier))
                       ("Manifest" . ,(symbol-name (plist-get info :format)))
                       ("License" . ,(or (plist-get info :license) "Unspecified"))
                       ("Location" . ,(plist-get info :root))
                       ("User Data" . ,(plist-get info :data-dir))
                       ("Entrypoint" . ,(plist-get info :entrypoint))
                       ("Launcher" . ,(symbol-name (plist-get info :launcher)))
                       ("Compatible" . ,(if (plist-get info :compatible) "Yes" "No"))
                       ("Trusted" . ,(if (plist-get info :trusted) "Yes" "No"))
                       ("Loaded" . ,(if (plist-get info :loaded) "Yes" "No"))))
          (insert (format "%-12s %s\n" (concat (car row) ":") (cdr row))))
        (when-let* ((desc (plist-get info :description)))
          (insert (format "\n%s\n" desc)))
        (goto-char (point-min)))
      (special-mode))
    (pop-to-buffer buf)))

(defun lispm-desktop-bundle-show-contents (bundle-or-id)
  "Open the package contents directory of BUNDLE-OR-ID."
  (interactive
   (list (completing-read
          "Show package contents: "
          (mapcar #'lispm-desktop-bundle-identifier lispm-desktop-bundles--registry)
          nil t)))
  (let* ((bundle (lispm-desktop-bundle--resolve-arg bundle-or-id))
         (root (lispm-desktop-bundle-root bundle)))
    (if (fboundp 'lispm-desktop-finder-open-directory)
        (lispm-desktop-finder-open-directory root)
      (dired root))))

(defun lispm-desktop-bundle-finder-icon (path)
  "Return the Finder icon specification for `.lapp' directory PATH."
  (condition-case nil
      (lispm-desktop-bundle--icon-spec (lispm-desktop-bundle-read path) t)
    (lispm-desktop-bundle-error lispm-desktop-bundle--default-large-icon)))

(defun lispm-desktop-bundle-finder-menu-items (target)
  "Return Finder context menu items for bundle TARGET (path or app symbol)."
  (when-let* ((bundle (condition-case nil
                          (cond
                           ((and (stringp target) (lispm-desktop-bundle-dir-p target))
                            (lispm-desktop-bundle-read target))
                           ((symbolp target)
                            (lispm-desktop-bundle-find target)))
                        (lispm-desktop-bundle-error nil))))
    (let ((id (lispm-desktop-bundle-identifier bundle))
          (root (lispm-desktop-bundle-root bundle))
          (managed (lispm-desktop-bundle--managed-p bundle)))
      (delq nil
            (list
             (list :label "Get Info"
                   :action (lambda () (lispm-desktop-bundle-show-info bundle)))
             (list :label "Show Package Contents"
                   :action (lambda () (lispm-desktop-bundle-show-contents bundle)))
             (unless managed
               (list :label "Install to Applications"
                     :action (lambda () (lispm-desktop-bundle-install root nil t))))
             (when (lispm-desktop-bundle-trusted-p bundle)
               (list :label "Revoke Trust"
                     :action (lambda () (lispm-desktop-bundle-untrust id t)))))))))

(defun lispm-desktop-setup-bundles ()
  "Discover and register `.lapp' bundles at desktop startup."
  (lispm-desktop-bundles-refresh))

(provide 'lispm-desktop-bundles)
;;; lispm-desktop-bundles.el ends here
