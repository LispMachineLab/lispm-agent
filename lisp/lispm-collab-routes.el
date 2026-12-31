;;; lispm-collab-routes.el --- Durable native request recipients -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Request ids belong to a caller session, not to the global agent roster.
;; Keep their exact recipient session ids in the caller's transcript header.
;; Resolving a route consults only live native agents: it never resumes one.

;;; Code:

(require 'lispm-core)
(require 'lispm-transcript)
(require 'json)

(declare-function lispm-session-buffer "lispm-session" (agent &optional new))
(declare-function lispm-save-session "lispm-session" (agent))

(defun lispm-collab-route--read ()
  "Read the current transcript's request-to-session object."
  (save-match-data
    (let* ((case-fold-search t)
           (text (cdr (assoc-string "collab_routes" (lispm-transcript-keywords) t)))
           (routes (if text
                       (json-parse-string text :object-type 'hash-table)
                     (make-hash-table :test #'equal))))
      (unless (hash-table-p routes)
        (error "Invalid collaboration routes header"))
      (maphash (lambda (request session)
                 (unless (and (stringp request) (stringp session))
                   (error "Invalid collaboration route entry")))
               routes)
      routes)))

(defun lispm-collab-route--write (routes)
  "Write ROUTES to the current transcript's header, never its body."
  (save-match-data
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((case-fold-search t)
              (limit (save-excursion
                       (if (re-search-forward "^\\* " nil t)
                           (match-beginning 0)
                         (point-max))))
              (line (concat "#+lispm_collab_routes: " (json-serialize routes))))
          (if (re-search-forward "^#\\+lispm_collab_routes:.*$" limit t)
              (replace-match line t t)
            (goto-char (point-min))
            (insert line "\n")))))))

(defun lispm-collab-route-record (caller request-id target)
  "Bind CALLER's REQUEST-ID to live native TARGET's exact session.
Persist the binding in CALLER's transcript, respecting session saving
settings.  A request already bound to another session is an error.
Return TARGET.  CALLER and TARGET are native agent objects."
  (unless (lispm-agent-p caller)
    (error "Collaboration routes require a native agent caller"))
  (unless (and (stringp request-id) (> (length request-id) 0))
    (error "Invalid collaboration request id"))
  (unless (and (lispm-agent-p target) (memq target (lispm-agents)))
    (error "Collaboration recipient is retired or not a live native agent"))
  (let ((session (lispm-agent-id target)))
    (unless (and (stringp session) (> (length session) 0))
      (error "Collaboration recipient has no session id"))
    (with-current-buffer (lispm-session-buffer caller)
      (let* ((routes (lispm-collab-route--read))
             (old (gethash request-id routes)))
        (when (and old (not (equal old session)))
          (error "Request %s already has another recipient" request-id))
        (puthash request-id session routes)
        (lispm-collab-route--write routes)))
    (lispm-save-session caller)
    target))

(defun lispm-collab-route-target (caller request-id)
  "Return the live native recipient of CALLER's REQUEST-ID.
Read CALLER's transcript header, independent of the selected buffer.
Signal an error for an unknown request or a retired recipient.  Never
resume a session or fall back to an agent's role or display name."
  (unless (lispm-agent-p caller)
    (error "Collaboration request %s requires a native agent caller" request-id))
  (let ((session (with-current-buffer (lispm-session-buffer caller)
                   (gethash request-id (lispm-collab-route--read)))))
    (unless session
      (error "Unknown collaboration request %s in caller session" request-id))
    (or (seq-find (lambda (agent) (equal session (lispm-agent-id agent)))
                  (lispm-agents))
        (error "Recipient of request %s is retired or no longer live" request-id))))

(provide 'lispm-collab-routes)
;;; lispm-collab-routes.el ends here
