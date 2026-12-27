;;; lispm-policy.el --- Permission policy algebra for lispm  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Default permission policy, action ordering (`deny' < `ask' < `auto'),
;; implied permissions, legacy fallbacks, and effective policy evaluation.

;;; Code:

(require 'cl-lib)
(require 'lispm-core)

(defcustom lispm-default-policy
  '((read . auto) (memory . auto) (comm . auto) (lisp . auto) (write . ask) (shell . ask)
    (exec . ask) (mcp . ask) (web . ask))
  "Default approval policy: an alist from permission class to action.
Classes are `read' (inspect files, buffers and Emacs state),
`memory' (the agent's own memory and tasks), `comm' (talk to other
agents), `lisp' (run Lisp programs whose effects are tool calls, each
under the policy: run_lisp), `write' (change files or buffers),
`shell' (run shell commands, on the machine of the agent's root),
`exec' (evaluate any Lisp in Emacs), `mcp' (tools of MCP servers,
unless `lispm-mcp-servers' gives a server's tools another class) and
`web' \(search the web and fetch pages).  Actions are `auto' (run at
once), `ask' \(wait for the user's approval) and `deny'.  An agent's
:policy overrides entries here.  A policy that does not name `shell'
gives it the action it gives `exec', the class of shell commands
until they had one of their own (see `lispm--permission-fallbacks')."
  :type '(alist :key-type symbol
                :value-type (choice (const auto) (const ask) (const deny)))
  :group 'lispm)


(defconst lispm-policy-actions '(deny ask auto)
  "Policy actions, from the strictest to the most permissive.")

(defun lispm-stricter (a b)
  "The stricter of the policy actions A and B.
An unknown action counts as the strictest, as `deny' does."
  (let ((rank (lambda (action) (or (cl-position action lispm-policy-actions) 0))))
    (if (<= (funcall rank a) (funcall rank b)) a b)))

(defconst lispm--implied-permissions '((lisp read))
  "Classes whose tools also do what tools of other classes do.
Each entry is (CLASS . OTHERS): a Lisp program reads Emacs state
itself, so an agent that may not read may not run one either.")

(defconst lispm--permission-fallbacks '((shell . exec))
  "Classes split from another, each (CLASS . FROM).
A policy that does not name CLASS gives it the action it gives FROM, so
that policies written before the split mean what they meant: shell
commands were of class `exec', as Lisp is, until they had a class of
their own.")

(defun lispm-policy-lookup (permission policy)
  "The action POLICY, an alist, gives the class PERMISSION, or nil.
A class split from another that POLICY does not name gets the action
POLICY gives that one (see `lispm--permission-fallbacks')."
  (or (alist-get permission policy)
      (when-let* ((from (alist-get permission lispm--permission-fallbacks)))
        (lispm-policy-lookup from policy))))

(defun lispm-policy-action (agent permission)
  "Action AGENT's policy prescribes for tools of class PERMISSION.
An agent with a ceiling gets the stricter of its own policy's action
and the ceiling's.  A class that implies others (see
`lispm--implied-permissions') gets the strictest of their actions.
Each policy looked at gives a class it does not name the action of the
class it was split from, if any (see `lispm--permission-fallbacks')."
  (let ((action (or (lispm-policy-lookup permission (lispm-principal-policy agent))
                    (lispm-policy-lookup permission lispm-default-policy)
                    'ask))
        (ceiling (lispm-principal-ceiling agent)))
    (dolist (other (alist-get permission lispm--implied-permissions))
      (setq action (lispm-stricter action (lispm-policy-action agent other))))
    (if ceiling
        (lispm-stricter action (or (lispm-policy-lookup permission ceiling) 'ask))
      action)))

(defun lispm-policy (agent)
  "AGENT's effective policy: an alist from each permission class to its action."
  (mapcar (lambda (class) (cons class (lispm-policy-action agent class)))
          (delete-dups (mapcar #'car (append lispm-default-policy
                                             lispm--permission-fallbacks
                                             (lispm-principal-policy agent)
                                             (lispm-principal-ceiling agent))))))


(provide 'lispm-policy)
;;; lispm-policy.el ends here
