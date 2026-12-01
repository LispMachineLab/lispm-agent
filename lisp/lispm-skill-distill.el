;;; lispm-skill-distill.el --- Staged procedural skill distillation from trajectories  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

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

;; Close the episodic-to-procedural learning loop (#220):
;;   1. Extract recurring multi-step successful tool trajectories across
;;      completed session transcripts and rolled-up `episodes/*.org'.
;;   2. Validate candidate Org skill headers (`#+title', `#+description')
;;      and parse `:lispm load' Emacs Lisp blocks via `read' WITHOUT
;;      evaluating untrusted code.
;;   3. Stage candidates in `skill-candidates/<name>.org' (`PENDING',
;;      `APPROVED', `REJECTED') with provenance links, and promote into
;;      `lispm-skills-write-directory' ONLY upon explicit user approval via
;;      `lispm-promote-skill-candidate' / `lispm-install-skill'.
;;
;; Model Basis Proof:
;;   Domain: Safe episodic-to-procedural skill synthesis and promotion.
;;   Basis: (lispm-skill-distill-extract-patterns,
;;           lispm-skill-distill-validate,
;;           lispm-skill-distill-stage-candidate,
;;           lispm-promote-skill-candidate).
;;   1. Minimality: Mining without static validation admits broken Lisp;
;;      staging without explicit promotion violates LispM's `:always-ask'
;;      trust boundary (`DESIGN.org').
;;   2. Tightness: Every staged file is syntactically valid Org + readable
;;      Emacs Lisp forms; zero code runs until promotion.
;;   3. Orthogonality: Candidate mining/staging is decoupled from
;;      `lispm-skills' runtime loading and hash pinning.
;;   4. Canonicity: Promotes exclusively into `lispm-skills-write-directory'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-core)
(require 'lispm-transcript)
(require 'lispm-tools)
(require 'lispm-memory-store)
(require 'lispm-episodes)
(require 'lispm-skills-core)
(require 'lispm-skills)

;;;; Customization

(defcustom lispm-skill-candidates-directory nil
  "Directory holding staged candidate skills (`<name>.org').
Nil defaults to `skill-candidates/' inside `lispm-directory'."
  :type '(choice (const :tag "`skill-candidates/' in `lispm-directory'" nil)
                 directory)
  :group 'lispm)

(defcustom lispm-skill-distill-min-occurrences 2
  "Minimum trajectory recurrences required before staging a candidate skill."
  :type 'natnum
  :group 'lispm)

(defcustom lispm-skill-distill-auto-stage t
  "When non-nil, stage candidate skills at idle after episode rollups."
  :type 'boolean
  :group 'lispm)

;;;; Directory & static validation (zero `eval')

(defun lispm-skill-distill-directory ()
  "Return the absolute directory storing staged candidate `.org' skills."
  (file-name-as-directory
   (expand-file-name (or lispm-skill-candidates-directory
                         (expand-file-name "skill-candidates/"
                                           lispm-directory)))))

(defun lispm-skill-distill--candidate-file (name)
  "Validate candidate NAME and return its path inside `skill-candidates/'."
  (condition-case err
      (lispm-skills-check-name name)
    (error
     (signal 'lispm-skill-distill-error
             (list (format "Invalid skill candidate name %S: %s"
                           name (error-message-string err))))))
  (let* ((dir (lispm-skill-distill-directory))
         (file (expand-file-name (concat name ".org") dir)))
    (unless (equal (file-name-directory file) dir)
      (signal 'lispm-skill-distill-error
              (list (format "Candidate path escapes staging directory: %s" name))))
    file))

(defun lispm-skill-distill--header-alist (text)
  "Parse leading `#+KEY: VALUE' lines in Org TEXT as a downcased alist."
  (let (headers)
    (with-temp-buffer
      (insert (or text ""))
      (goto-char (point-min))
      (let ((case-fold-search t))
        (while (looking-at "^#\\+\\([a-z0-9_-]+\\):[ \t]*\\(.*?\\)[ \t]*$")
          (push (cons (downcase (match-string-no-properties 1))
                      (match-string-no-properties 2))
                headers)
          (forward-line 1))))
    (nreverse headers)))

(defun lispm-skill-distill--check-src-balance (text)
  "Signal `lispm-skill-distill-error' if TEXT has unclosed `#+begin_src'."
  (with-temp-buffer
    (insert (or text ""))
    (goto-char (point-min))
    (let ((case-fold-search t)
          (depth 0))
      (while (re-search-forward
              "^[ \t]*#\\+\\(begin_src\\|end_src\\)\\b" nil t)
        (if (string-equal-ignore-case (match-string 1) "begin_src")
            (cl-incf depth)
          (cl-decf depth)
          (when (< depth 0)
            (signal 'lispm-skill-distill-error
                    '("Unmatched #+end_src in candidate skill")))))
      (unless (zerop depth)
        (signal 'lispm-skill-distill-error
                '("Unclosed #+begin_src block in candidate skill"))))))

(defun lispm-skill-distill-validate (text &optional name)
  "Statically validate candidate Org skill TEXT (and optional NAME).
Parse `:lispm load' blocks with `read' without evaluating any code.
Return plist `(:ok t :name :title :description :forms :tools)' or
signal `lispm-skill-distill-error'."
  (when name
    (condition-case err
        (lispm-skills-check-name name)
      (error (signal 'lispm-skill-distill-error
                     (list (error-message-string err))))))
  (lispm-skill-distill--check-src-balance text)
  (let* ((headers (lispm-skill-distill--header-alist text))
         (title (string-trim (or (cdr (assoc "title" headers)) "")))
         (desc (string-trim (or (cdr (assoc "description" headers)) ""))))
    (when (string-empty-p title)
      (signal 'lispm-skill-distill-error
              '("Candidate skill lacks a non-empty #+title header")))
    (when (string-empty-p desc)
      (signal 'lispm-skill-distill-error
              '("Candidate skill lacks a non-empty #+description header")))
    (let ((forms (condition-case err
                     (lispm-skills-forms text)
                   (error
                    (signal 'lispm-skill-distill-error
                            (list (error-message-string err)))))))
      (list :ok t
            :name name
            :title title
            :description desc
            :forms forms
            :tools (mapcar #'car (mapcan #'lispm-skills-tool-forms forms))))))

;;;; Trajectory mining across transcripts & episodes

(defun lispm-skill-distill--turn-trajectories (file)
  "Extract successful multi-tool turn trajectories from session FILE.
Each item is `(:signature LIST :calls LIST :file FILE)'."
  (let ((text (lispm-file-text file))
        trajectories)
    (with-temp-buffer
      (insert text)
      (let ((sections (lispm-transcript-sections))
            cur-calls)
        (dolist (sec (append sections (list '(:kind user))))
          (pcase (plist-get sec :kind)
            ((or 'user 'message 'event)
             (when (>= (length cur-calls) 2)
               (let* ((ordered (nreverse cur-calls))
                      (names (mapcar (lambda (c) (plist-get c :name)) ordered))
                      (sig (let (acc prev)
                             (dolist (n names (nreverse acc))
                               (unless (equal n prev)
                                 (push n acc)
                                 (setq prev n))))))
                 (when (>= (length sig) 2)
                   (push (list :signature sig :calls ordered :file file)
                         trajectories))))
             (setq cur-calls nil))
            ('assistant
             (unless (plist-get sec :ignore)
               (dolist (part (lispm-transcript-parts sec))
                 (when (and (eq (plist-get part :kind) 'tool)
                            (equal (plist-get part :state) "DONE")
                            (not (plist-get part :error)))
                   (push (list :name (plist-get part :name)
                               :summary (lispm-transcript-summary
                                         (plist-get part :input))
                               :input (plist-get part :input))
                         cur-calls)))))))))
    (nreverse trajectories)))

(defun lispm-skill-distill--session-files (agent)
  "Return recorded session `.org' files for AGENT (or all projects if nil)."
  (if (lispm-agent-p agent)
      (let ((dir (expand-file-name
                  "sessions/"
                  (lispm-project-directory (lispm-agent-root agent)))))
        (and (file-directory-p dir)
             (directory-files dir t "\\.org\\'")))
    (append (file-expand-wildcards
             (expand-file-name "projects/*/sessions/*.org" lispm-directory))
            (file-expand-wildcards
             (expand-file-name "system/sessions/*.org" lispm-directory)))))

(defun lispm-skill-distill--matching-episodes (agent session-files)
  "Return episode links whose date or content matches supporting SESSION-FILES."
  (let ((episodes (if (lispm-agent-p agent)
                      (append (lispm-episodes-files agent 'day)
                              (lispm-episodes-files agent 'week)
                              (lispm-episodes-files agent 'month))
                    (file-expand-wildcards
                     (expand-file-name "projects/*/episodes/*.org"
                                       lispm-directory))))
        dates names refs)
    (dolist (sf session-files)
      (let ((base (file-name-base sf)))
        (push (file-name-nondirectory sf) names)
        (when (string-match "\\`\\([0-9]\\{4\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)" base)
          (push (format "%s-%s-%s"
                        (match-string 1 base)
                        (match-string 2 base)
                        (match-string 3 base))
                dates)
          (push (format "%s-%s" (match-string 1 base) (match-string 2 base))
                dates))))
    (dolist (ep episodes)
      (let ((ep-base (file-name-base ep)))
        (when (or (member ep-base dates)
                  (let ((txt (ignore-errors (lispm-file-text ep))))
                    (and txt (seq-some (lambda (n) (string-search n txt)) names))))
          (push (format "[[file:%s]]" (abbreviate-file-name ep)) refs))))
    (delete-dups (nreverse refs))))

(defun lispm-skill-distill--slug (words)
  "Build a valid `lispm-skills-check-name' slug from tool WORDS."
  (let* ((raw (downcase (string-join words "-")))
         (clean (replace-regexp-in-string "[^a-z0-9_-]+" "-" raw))
         (trimmed (replace-regexp-in-string "\\`-\\|-\\'" "" clean))
         (base (concat "workflow-" (if (string-empty-p trimmed) "pattern" trimmed))))
    (substring base 0 (min 64 (length base)))))

(defun lispm-skill-distill-extract-patterns (&optional agent min-occurrences)
  "Mine recurring multi-step tool trajectories for AGENT.
Return pattern plists `(:name :title :description :signature :occurrences
:provenance :examples)' occurring at least MIN-OCCURRENCES times."
  (let* ((min-occ (max 1 (or min-occurrences lispm-skill-distill-min-occurrences)))
         (files (lispm-skill-distill--session-files agent))
         (groups (make-hash-table :test #'equal))
         patterns)
    (dolist (file files)
      (dolist (tr (lispm-skill-distill--turn-trajectories file))
        (let ((sig (plist-get tr :signature)))
          (puthash sig (cons tr (gethash sig groups)) groups))))
    (maphash
     (lambda (sig items)
       (when (>= (length items) min-occ)
         (let* ((ordered (nreverse items))
                (src-files (delete-dups (mapcar (lambda (it) (plist-get it :file))
                                                ordered)))
                (ep-links (lispm-skill-distill--matching-episodes agent src-files))
                (name (lispm-skill-distill--slug sig))
                (arrow (string-join sig " -> "))
                (prov (delete-dups
                       (append
                        (mapcar (lambda (f)
                                  (format "[[file:%s]]" (abbreviate-file-name f)))
                                src-files)
                        (seq-take ep-links 3))))
                (examples
                 (seq-take
                  (delq nil
                        (mapcar
                         (lambda (it)
                           (mapconcat
                            (lambda (c)
                              (if (plist-get c :summary)
                                  (format "%s(%s)" (plist-get c :name)
                                          (plist-get c :summary))
                                (plist-get c :name)))
                            (plist-get it :calls) " -> "))
                         ordered))
                  3)))
           (push (list :name name
                       :title (format "Workflow: %s" arrow)
                       :description
                       (format "Recurring %d-step procedure (%s) distilled from %d turns."
                               (length sig) arrow (length ordered))
                       :signature sig
                       :occurrences (length ordered)
                       :provenance prov
                       :examples examples)
                 patterns))))
     groups)
    (sort patterns (lambda (a b)
                     (> (plist-get a :occurrences)
                        (plist-get b :occurrences))))))

;;;; Staging, listing, rejection, and user-gated promotion

(defun lispm-skill-distill--render-candidate (title description instructions
                                                    &optional code provenance
                                                    occurrences status)
  "Render candidate `.org' content with status and provenance headers."
  (let ((one (lambda (s)
               (replace-regexp-in-string "[ \t\n\r]+" " " (string-trim s))))
        (st (upcase (format "%s" (or status 'pending)))))
    (concat "#+title: " (funcall one title) "\n"
            "#+description: " (funcall one description) "\n"
            "#+lispm_status: " st "\n"
            (if occurrences
                (format "#+lispm_occurrences: %d\n" occurrences)
              "")
            (if provenance
                (concat "#+lispm_provenance: "
                        (string-join provenance " ") "\n")
              "")
            "\n"
            (string-trim instructions) "\n"
            (if (and code (not (string-blank-p code)))
                (concat "\n* The code\n\n#+begin_src emacs-lisp :lispm load\n"
                        (org-escape-code-in-string (string-trim code))
                        "\n#+end_src\n")
              ""))))

(cl-defun lispm-skill-distill-stage-candidate
    (name title description instructions
          &key code provenance occurrences (status 'pending))
  "Validate and stage candidate skill NAME in `skill-candidates/<name>.org'.
Never evaluates CODE; signals `lispm-skill-distill-error' if invalid."
  (let* ((file (lispm-skill-distill--candidate-file name))
         (text (lispm-skill-distill--render-candidate
                title description instructions code provenance
                occurrences status))
         (checked (lispm-skill-distill-validate text name))
         (dir (file-name-directory file)))
    (make-directory dir t)
    (lispm-write-file-atomic file text)
    (append (list :file file
                  :status (intern (downcase (format "%s" status)))
                  :provenance provenance
                  :occurrences (or occurrences 1))
            checked)))

(defun lispm-distill-skills (&optional agent min-occurrences)
  "Extract recurring workflows for AGENT and stage valid `PENDING' candidates.
Existing `APPROVED' or `REJECTED' candidates of the same name are preserved."
  (interactive)
  (let ((patterns (lispm-skill-distill-extract-patterns agent min-occurrences))
        staged)
    (dolist (pat patterns)
      (let* ((name (plist-get pat :name))
             (file (lispm-skill-distill--candidate-file name))
             (existing-headers (and (file-exists-p file)
                                    (lispm-skill-distill--header-alist
                                     (lispm-file-text file))))
             (existing-status (upcase (or (cdr (assoc "lispm_status"
                                                      existing-headers))
                                          ""))))
        (unless (member existing-status '("APPROVED" "REJECTED"))
          (let ((body
                 (concat "* Steps\n\n"
                         (mapconcat (lambda (tool)
                                      (format "1. Invoke `%s`." tool))
                                    (plist-get pat :signature) "\n")
                         (if (plist-get pat :examples)
                             (concat "\n\n* Observed trajectories\n\n"
                                     (mapconcat (lambda (ex) (concat "- " ex))
                                                (plist-get pat :examples) "\n"))
                           "")
                         (if (plist-get pat :provenance)
                             (concat "\n\n* Provenance\n\n"
                                     (mapconcat (lambda (p) (concat "- " p))
                                                (plist-get pat :provenance) "\n"))
                           ""))))
            (push (lispm-skill-distill-stage-candidate
                   name
                   (plist-get pat :title)
                   (plist-get pat :description)
                   body
                   :provenance (plist-get pat :provenance)
                   :occurrences (plist-get pat :occurrences)
                   :status 'pending)
                  staged)))))
    (nreverse staged)))

(defun lispm-skill-distill--read-candidate (file)
  "Read candidate skill metadata from FILE without evaluating code."
  (let* ((text (lispm-file-text file))
         (name (file-name-base file))
         (headers (lispm-skill-distill--header-alist text))
         (status (intern (downcase (or (cdr (assoc "lispm_status" headers))
                                       "pending"))))
         (occ (string-to-number (or (cdr (assoc "lispm_occurrences" headers))
                                    "1")))
         (prov (split-string (or (cdr (assoc "lispm_provenance" headers)) "")
                             " " t))
         (valid (condition-case nil
                    (lispm-skill-distill-validate text name)
                  (lispm-skill-distill-error nil))))
    (list :name name
          :title (or (cdr (assoc "title" headers)) name)
          :description (or (cdr (assoc "description" headers)) "")
          :status status
          :occurrences occ
          :provenance prov
          :valid (and valid t)
          :tools (plist-get valid :tools)
          :file file)))

(defun lispm-skill-candidates (&optional status)
  "Return staged skill candidate plists, optionally filtered by STATUS symbol."
  (let ((dir (lispm-skill-distill-directory)))
    (when (file-directory-p dir)
      (let ((all (mapcar #'lispm-skill-distill--read-candidate
                         (sort (directory-files dir t "\\`[^.].*\\.org\\'")
                               #'string<))))
        (if status
            (seq-filter (lambda (c) (eq (plist-get c :status) status)) all)
          all)))))

(defun lispm-skill-distill--set-status (file new-status)
  "Rewrite `#+lispm_status:' in candidate FILE to NEW-STATUS atomically."
  (let* ((text (lispm-file-text file))
         (st (upcase (format "%s" new-status)))
         (updated
          (with-temp-buffer
            (insert text)
            (goto-char (point-min))
            (let ((case-fold-search t))
              (if (re-search-forward "^#\\+lispm_status:.*$" nil t)
                  (replace-match (concat "#+lispm_status: " st) t t)
                (when (re-search-forward "^#\\+description:.*\n" nil t)
                  (insert "#+lispm_status: " st "\n"))))
            (buffer-string))))
    (lispm-write-file-atomic file updated)))

(defun lispm-reject-skill-candidate (name)
  "Mark staged skill candidate NAME as `REJECTED'."
  (interactive
   (list (completing-read
          (lispm-tr "Reject skill candidate: ")
          (mapcar (lambda (c) (plist-get c :name))
                  (lispm-skill-candidates 'pending))
          nil t)))
  (let ((file (lispm-skill-distill--candidate-file name)))
    (unless (file-regular-p file)
      (signal 'lispm-skill-distill-error
              (list (format "No skill candidate named %s" name))))
    (lispm-skill-distill--set-status file 'rejected)
    file))

(defun lispm-skill-distill--clean-for-install (text)
  "Strip internal `#+lispm_*:' staging headers from candidate TEXT."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((case-fold-search t))
      (while (re-search-forward
              "^#\\+lispm_\\(?:status\\|occurrences\\|provenance\\):.*\n"
              nil t)
        (replace-match "")))
    (buffer-string)))

(defun lispm-promote-skill-candidate (name &optional noconfirm)
  "Validate and promote staged candidate NAME into user skills.
Unless NOCONFIRM is non-nil, `lispm-install-skill' shows the code or diff
and requires explicit user confirmation before installing."
  (interactive
   (list (completing-read
          (lispm-tr "Promote skill candidate: ")
          (mapcar (lambda (c) (plist-get c :name))
                  (lispm-skill-candidates 'pending))
          nil t)))
  (let ((file (lispm-skill-distill--candidate-file name)))
    (unless (file-regular-p file)
      (signal 'lispm-skill-distill-error
              (list (format "No skill candidate named %s" name))))
    (let* ((raw (lispm-file-text file))
           (_ (lispm-skill-distill-validate raw name))
           (clean (lispm-skill-distill--clean-for-install raw))
           (tmp-dir (make-temp-file "lispm-promote-" t))
           (staged-copy (expand-file-name (concat name ".org") tmp-dir)))
      (unwind-protect
          (progn
            (let ((coding-system-for-write 'utf-8))
              (write-region clean nil staged-copy nil 'silent))
            (prog1 (lispm-install-skill staged-copy noconfirm)
              (lispm-skill-distill--set-status file 'approved)))
        (when (file-directory-p tmp-dir)
          (delete-directory tmp-dir t))))))

;;;; Idle episode-rollup hook & deferred tool

(defun lispm-skill-distill--on-rollup (agent _kind _target _file)
  "Schedule background candidate extraction after AGENT rolls up episodes."
  (when lispm-skill-distill-auto-stage
    (lispm-when-idle (cons 'skill-distill (and (lispm-agent-p agent)
                                               (lispm-agent-root agent)))
                     #'lispm-distill-skills agent)))

(add-hook 'lispm-episode-rollup-functions #'lispm-skill-distill--on-rollup)

(lispm-deftool distill_skills
    ((min_occurrences integer "Minimum trajectory recurrences (default 2)."
                      :optional t))
  "Mine completed sessions and episodes for recurring multi-step tool
workflows, validate them statically, and stage `PENDING' candidates in
`skill-candidates/' for user review and promotion."
  :permission memory
  :deferred t
  (let ((staged (lispm-distill-skills lispm-current-agent min_occurrences)))
    (if (null staged)
        "No new recurring skill candidates found."
      (concat (format "Staged %d candidate skill(s) for review:\n"
                      (length staged))
              (mapconcat (lambda (c)
                           (format "- %s (%d occurrences): %s [%s]"
                                   (plist-get c :name)
                                   (plist-get c :occurrences)
                                   (plist-get c :description)
                                   (abbreviate-file-name (plist-get c :file))))
                         staged "\n")))))

(provide 'lispm-skill-distill)

;;; lispm-skill-distill.el ends here
