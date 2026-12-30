;;; lispm-merkle-test.el --- Tests for internal Merkle CAS, hidden forks, and 3-way merge  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests for `lispm-merkle.el':
;;   1. Content-addressed Merkle snapshots on non-git directories.
;;   2. Per-turn `:TREE:' recording and historical time-travel materialization.
;;   3. Fork diff and clean 3-way merge back into origin with workspace cleanup.
;;   4. Conflict detection leaving origin untouched.

;;; Code:

(require 'ert)
(require 'lispm-test)

(defun lispm-merkle-test--read (file)
  "Return the full string contents of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun lispm-merkle-test--write (file content)
  "Write CONTENT to FILE, creating parent directories as needed."
  (make-directory (file-name-directory file) t)
  (with-temp-file file
    (insert content)))

(ert-deftest lispm-merkle-test-cas-content-addressed ()
  "Merkle snapshots are content-addressed, work without git, and skip ignored dirs."
  (lispm-test-env
    (let* ((dir (file-name-as-directory (expand-file-name "plain-dir" tmp)))
           (store (lispm-merkle-store-directory dir)))
      (make-directory dir t)
      (lispm-merkle-test--write (expand-file-name "a.txt" dir) "hello\n")
      (lispm-merkle-test--write (expand-file-name "node_modules/pkg/index.js" dir) "ignored\n")
      (let ((t1 (lispm-merkle-snapshot dir store)))
        (should (stringp t1))
        (should (= (length t1) 40))
        (should-not (file-exists-p (expand-file-name ".git" dir)))
        ;; Mutating an ignored directory does not change the Merkle root.
        (lispm-merkle-test--write (expand-file-name "node_modules/pkg/index.js" dir) "changed\n")
        (should (equal (lispm-merkle-snapshot dir store) t1))
        ;; Mutating a tracked file changes the root; restoring yields the exact same OID.
        (lispm-merkle-test--write (expand-file-name "a.txt" dir) "world\n")
        (let ((t2 (lispm-merkle-snapshot dir store)))
          (should-not (equal t2 t1))
          (lispm-merkle-test--write (expand-file-name "a.txt" dir) "hello\n")
          (should (equal (lispm-merkle-snapshot dir store) t1)))))))

(defun lispm-merkle-test--wait-idle (agent)
  "Wait until AGENT is idle and any async Merkle snapshot has finished."
  (should (lispm-test--wait (lambda ()
                              (and (funcall (lispm-test--idle-p agent))
                                   (not (lispm-merkle-busy-p agent)))))))

(ert-deftest lispm-merkle-test-time-travel-fork ()
  "Isolated fork at turn 1 materializes turn 1's Merkle tree without touching origin."
  (lispm-test-env
    (let ((lispm-merkle-auto-snapshot t)
          (lispm-workspace-directory (file-name-as-directory (expand-file-name "ws" tmp)))
          (default-directory project))
      (lispm-merkle-test--write (expand-file-name "a.txt" project) "version-1\n")
      (let ((orig (lispm-start)))
        (setq lispm-test--scripts
              `((assistant@project
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Turn one done."))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Turn two done.")))))
        (lispm-tell orig "Do turn one")
        (lispm-merkle-test--wait-idle orig)
        ;; Mutate origin before turn two.
        (lispm-merkle-test--write (expand-file-name "a.txt" project) "version-2\n")
        (lispm-merkle-test--write (expand-file-name "b.txt" project) "from-turn-2\n")
        (lispm-tell orig "Do turn two")
        (lispm-merkle-test--wait-idle orig)
        ;; Both assistant turns recorded distinct `:TREE:' OIDs.
        (let* ((orig-buf (lispm-agent-buffer orig))
               (trees (with-current-buffer orig-buf
                        (mapcar (lambda (s)
                                  (cdr (assoc "TREE" (lispm-transcript-properties
                                                      (plist-get s :body)
                                                      (plist-get s :end)))))
                                (seq-filter (lambda (s) (eq (plist-get s :kind) 'assistant))
                                            (lispm-transcript-sections)))))
               (fork (with-current-buffer orig-buf
                       (goto-char (point-min))
                       (should (search-forward "Turn one done." nil t))
                       (lispm-fork-at-point nil t))))
          (should (= (length trees) 2))
          (should (cl-every #'stringp trees))
          (should-not (equal (nth 0 trees) (nth 1 trees)))
          ;; Fork root is a hidden materialized workspace holding turn 1's state.
          (let ((fork-root (lispm-agent-root fork)))
            (should-not (equal (file-truename fork-root) (file-truename project)))
            (should (file-in-directory-p (file-truename fork-root)
                                         (file-truename (lispm-merkle-forks-root))))
            (should (equal (lispm-merkle-test--read (expand-file-name "a.txt" fork-root))
                           "version-1\n"))
            (should-not (file-exists-p (expand-file-name "b.txt" fork-root))))
          ;; Origin still has turn 2's state untouched and no `.git' created.
          (should (equal (lispm-merkle-test--read (expand-file-name "a.txt" project))
                         "version-2\n"))
          (should (equal (lispm-merkle-test--read (expand-file-name "b.txt" project))
                         "from-turn-2\n"))
          (should-not (file-exists-p (expand-file-name ".git" project))))))))

(ert-deftest lispm-merkle-test-3way-merge-clean ()
  "3-way merge combines concurrent origin and fork edits and removes the hidden workspace."
  (lispm-test-env
    (let ((lispm-merkle-auto-snapshot t)
          (lispm-workspace-directory (file-name-as-directory (expand-file-name "ws" tmp)))
          (default-directory project))
      (lispm-merkle-test--write (expand-file-name "a.txt" project) "orig-a\n")
      (lispm-merkle-test--write (expand-file-name "c.txt" project) "orig-c\n")
      (let ((orig (lispm-start)))
        (setq lispm-test--scripts
              `((assistant@project
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Ready.")))))
        (lispm-tell orig "Start")
        (lispm-merkle-test--wait-idle orig)
        (let* ((fork (with-current-buffer (lispm-agent-buffer orig)
                       (goto-char (point-max))
                       (lispm-fork-at-point nil t)))
               (fork-root (lispm-agent-root fork)))
          ;; Fork edits c.txt and adds new.txt; user concurrently edits a.txt in origin.
          (lispm-merkle-test--write (expand-file-name "c.txt" fork-root) "fork-c\n")
          (lispm-merkle-test--write (expand-file-name "new.txt" fork-root) "brand-new\n")
          (lispm-merkle-test--write (expand-file-name "a.txt" project) "user-a\n")
          ;; Diff shows fork's changes against base.
          (let ((diff (lispm-fork-diff fork)))
            (should (string-match-p "fork-c" diff))
            (should (string-match-p "brand-new" diff)))
          ;; 3-way merge preserves both user-a and fork-c + new.txt, then cleans up workspace.
          (let ((res (lispm-fork-merge fork)))
            (should (eq (plist-get res :status) 'merged))
            (should (equal (lispm-merkle-test--read (expand-file-name "a.txt" project))
                           "user-a\n"))
            (should (equal (lispm-merkle-test--read (expand-file-name "c.txt" project))
                           "fork-c\n"))
            (should (equal (lispm-merkle-test--read (expand-file-name "new.txt" project))
                           "brand-new\n"))
            (should-not (file-exists-p fork-root))
            ;; Second merge is rejected after isolation metadata is cleared.
            (should-error (lispm-fork-merge fork) :type 'user-error)))))))

(ert-deftest lispm-merkle-test-3way-merge-conflict ()
  "Conflicting edits report conflict without modifying origin or deleting fork workspace."
  (lispm-test-env
    (let ((lispm-merkle-auto-snapshot t)
          (lispm-workspace-directory (file-name-as-directory (expand-file-name "ws" tmp)))
          (default-directory project))
      (lispm-merkle-test--write (expand-file-name "shared.txt" project) "base-line\n")
      (let ((orig (lispm-start)))
        (setq lispm-test--scripts
              `((assistant@project
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Ready.")))))
        (lispm-tell orig "Start")
        (lispm-merkle-test--wait-idle orig)
        (let* ((fork (with-current-buffer (lispm-agent-buffer orig)
                       (goto-char (point-max))
                       (lispm-fork-at-point nil t)))
               (fork-root (lispm-agent-root fork)))
          (lispm-merkle-test--write (expand-file-name "shared.txt" fork-root) "fork-line\n")
          (lispm-merkle-test--write (expand-file-name "shared.txt" project) "user-line\n")
          (let ((res (lispm-fork-merge fork)))
            (should (eq (plist-get res :status) 'conflict))
            (should (member "shared.txt" (plist-get res :conflicts)))
            ;; Origin is untouched and fork workspace stays intact for inspection.
            (should (equal (lispm-merkle-test--read (expand-file-name "shared.txt" project))
                           "user-line\n"))
            (should (file-directory-p fork-root))))))))

(ert-deftest lispm-merkle-test-oversized-file-not-deleted ()
  "A base file that grows past `lispm-merkle-max-file-size' in a fork is not deleted."
  (lispm-test-env
    (let ((lispm-merkle-auto-snapshot t)
          (lispm-merkle-max-file-size 64)
          (lispm-workspace-directory (file-name-as-directory (expand-file-name "ws" tmp)))
          (default-directory project))
      (lispm-merkle-test--write (expand-file-name "data.txt" project) "small\n")
      (let ((orig (lispm-start)))
        (setq lispm-test--scripts
              `((assistant@project
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Ready.")))))
        (lispm-tell orig "Start")
        (lispm-merkle-test--wait-idle orig)
        (let* ((fork (with-current-buffer (lispm-agent-buffer orig)
                       (goto-char (point-max))
                       (lispm-fork-at-point nil t)))
               (fork-root (lispm-agent-root fork)))
          (lispm-merkle-test--write (expand-file-name "data.txt" fork-root)
                                    (make-string 128 ?x))
          (let ((res (lispm-fork-merge fork)))
            (should (eq (plist-get res :status) 'error))
            (should (member "data.txt" (plist-get res :excluded)))
            (should (equal (lispm-merkle-test--read (expand-file-name "data.txt" project))
                           "small\n"))
            (should (file-directory-p fork-root))))))))

(ert-deftest lispm-merkle-test-off-by-one-and-live-clamp ()
  "Forking on `* User' does not pick the next `* Assistant' tree, and skips live regions."
  (lispm-test-env
    (let ((lispm-merkle-auto-snapshot t)
          (lispm-workspace-directory (file-name-as-directory (expand-file-name "ws" tmp)))
          (default-directory project))
      (lispm-merkle-test--write (expand-file-name "f.txt" project) "v1\n")
      (let ((orig (lispm-start)))
        (setq lispm-test--scripts
              `((assistant@project
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Reply one."))
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Reply two.")))))
        (lispm-tell orig "Prompt one")
        (lispm-merkle-test--wait-idle orig)
        (lispm-merkle-test--write (expand-file-name "f.txt" project) "v2\n")
        (lispm-tell orig "Prompt two")
        (lispm-merkle-test--wait-idle orig)
        ;; Forking on `* User` (Prompt two) must get turn 1's tree (v1), NOT turn 2's (v2).
        (let* ((fork (with-current-buffer (lispm-agent-buffer orig)
                       (goto-char (point-min))
                       (should (search-forward "Prompt two" nil t))
                       (lispm-fork-at-point nil t)))
               (fork-root (lispm-agent-root fork)))
          (should (equal (lispm-merkle-test--read (expand-file-name "f.txt" fork-root))
                         "v1\n")))
        ;; Transient `lispm-live' text (real 'text value under unmarked * Assistant) is excluded.
        (with-temp-buffer
          (insert "* System\nS\n* User\nU\n* Assistant\n"
                  (propertize "partial stream" 'lispm-live 'text))
          (let ((prefix (lispm-transcript-prefix-at (point-max))))
            (should-not (string-match-p "partial stream" (plist-get prefix :text)))
            (should-not (string-match-p "\\* Assistant" (plist-get prefix :text)))))
        ;; Leading `:PROPERTIES:' drawer under `* Assistant' is NOT parsed as assistant text.
        (with-temp-buffer
          (org-mode)
          (insert "* System\nS\n* User\nHi\n* Assistant\n:PROPERTIES:\n:TREE: "
                  lispm-merkle-empty-tree "\n:END:\n** Reply\nHello.\n")
          (let* ((parsed (lispm-transcript-parse))
                 (asst (nth 1 (plist-get parsed :messages)))
                 (blocks (alist-get 'content asst)))
            (should (= (length blocks) 1))
            (should (equal (alist-get 'text (aref blocks 0)) "Hello."))))
        ;; Home directory and system agents are ineligible for auto-snapshots.
        (let ((home-agent (lispm-make-agent 'assistant (expand-file-name "~"))))
          (should-not (lispm-merkle--auto-eligible-p home-agent)))))))

(ert-deftest lispm-merkle-test-git-compat-and-security ()
  "Git repos honor .gitignore; untrusted stores, bad OIDs, .git files, and symlinks are blocked."
  (lispm-test-env
    (let* ((lispm-workspace-directory (file-name-as-directory (expand-file-name "ws" tmp)))
           (repo (file-name-as-directory (expand-file-name "git-repo" tmp)))
           (store (lispm-merkle-store-directory repo))
           (process-environment (lispm-git-environment)))
      (make-directory repo t)
      (should (zerop (call-process "git" nil nil nil "init" "-q" repo)))
      (lispm-merkle-test--write (expand-file-name ".gitignore" repo) ".env\n*.log\n")
      (lispm-merkle-test--write (expand-file-name "src.txt" repo) "tracked\n")
      (lispm-merkle-test--write (expand-file-name ".env" repo) "SECRET=123\n")
      (lispm-merkle-test--write (expand-file-name "debug.log" repo) "noisy\n")
      (let* ((base (lispm-merkle-snapshot repo store))
             (fork-dir (lispm-merkle-materialize store base
                                                 (lispm-merkle-workspace-path "sec-fork")
                                                 repo)))
        ;; .gitignore excluded .env and debug.log; materialized workspace is 0700.
        (should (file-exists-p (expand-file-name "src.txt" fork-dir)))
        (should-not (file-exists-p (expand-file-name ".env" fork-dir)))
        (should-not (file-exists-p (expand-file-name "debug.log" fork-dir)))
        (unless (eq system-type 'windows-nt)
          (should (= (logand (file-modes fork-dir) #o777) #o700)))
        ;; A regular file named `.git' inside the fork is excluded from snapshots.
        (lispm-merkle-test--write (expand-file-name ".git" fork-dir) "gitdir: /evil\n")
        (should-not (member ".git" (car (lispm-merkle--collect-files fork-dir))))
        ;; Untrusted store paths and option-injection OIDs are rejected.
        (should-error (lispm-merkle-ensure-store (expand-file-name "evil.git" tmp)))
        (should-error (lispm-merkle-diff store "--upload-pack=evil" base))
        (should-not (lispm-merkle-ref-p "refs/heads/main"))
        (should-not (lispm-merkle-ref-p "refs/merkle/../heads/main"))
        ;; Symlink target in origin is rejected before writing.
        (let ((escape (expand-file-name "escape.txt" tmp)))
          (lispm-merkle-test--write escape "untouched\n")
          (make-symbolic-link escape (expand-file-name "link.txt" repo))
          (lispm-merkle-test--write (expand-file-name "link.txt" fork-dir) "pwned\n")
          (let ((res (lispm-merkle-merge-back store base fork-dir repo)))
            (should (eq (plist-get res :status) 'error))
            (should (equal (lispm-merkle-test--read escape) "untouched\n"))))))))

(ert-deftest lispm-merkle-test-org-mode-delegation ()
  "Property writes, tags, subtree ends, and Org links delegate to native `org-mode'."
  (require 'ol)
  (should (eq (org-link-get-parameter "buffer" :follow) #'lispm--org-follow-buffer))
  (should (eq (org-link-get-parameter "agent" :follow) #'lispm--org-follow-agent))
  (should (eq (org-link-get-parameter "merkle" :follow) #'lispm--org-follow-merkle))
  (with-temp-buffer
    (org-mode)
    (insert "* Assistant\n** Reply\nHello\n* User\nNext\n")
    (lispm-transcript-set-property (point-min) "TREE" lispm-merkle-empty-tree)
    (should (equal (org-entry-get (point-min) "TREE") lispm-merkle-empty-tree))
    (should (equal (lispm-merkle-tree-at (current-buffer) (point-min)) lispm-merkle-empty-tree))
    (lispm-transcript-tag (point-min) "ignore")
    (should (member "ignore" (org-get-tags (point-min) t)))
    (let ((end (lispm-transcript-subtree-end (point-min) 1)))
      (goto-char end)
      (should (looking-at "\\* User")))))

(ert-deftest lispm-merkle-test-tracked-dist-and-editable-tail ()
  "Tracked files under ignored dirs survive merge; isolated forks end with `* User'."
  (lispm-test-env
    (let* ((lispm-merkle-auto-snapshot t)
           (lispm-workspace-directory (file-name-as-directory (expand-file-name "ws" tmp)))
           (repo (file-name-as-directory (expand-file-name "repo" tmp)))
           (process-environment (lispm-git-environment))
           (default-directory repo))
      (make-directory repo t)
      (should (zerop (call-process "git" nil nil nil "init" "-q" repo)))
      (lispm-merkle-test--write (expand-file-name "dist/index.js" repo) "tracked-dist\n")
      (lispm-merkle-test--write (expand-file-name "app.txt" repo) "v1\n")
      (let ((orig (lispm-start nil repo)))
        (setq lispm-test--scripts
              `((assistant@repo ,(lispm-test--msg "end_turn" (lispm-test--text "Done.")))))
        (lispm-tell orig "Init")
        (lispm-merkle-test--wait-idle orig)
        (let* ((fork (with-current-buffer (lispm-agent-buffer orig)
                       (goto-char (point-max))
                       (lispm-fork-at-point nil t)))
               (fork-root (lispm-agent-root fork)))
          ;; Fork buffer ends with an editable `* User` heading after `* From LispM`.
          (with-current-buffer (lispm-agent-buffer fork)
            (should (lispm-session-input-heading-p)))
          (lispm-merkle-test--write (expand-file-name "app.txt" fork-root) "v2\n")
          (let ((res (lispm-fork-merge fork)))
            (should (eq (plist-get res :status) 'merged))
            ;; Tracked `dist/index.js` was NOT deleted on merge!
            (should (equal (lispm-merkle-test--read (expand-file-name "dist/index.js" repo))
                           "tracked-dist\n"))
            (should (equal (lispm-merkle-test--read (expand-file-name "app.txt" repo))
                           "v2\n"))))))))

(ert-deftest lispm-test-fork-at-point-middle-turn ()
  "Forking at an earlier turn copies the verbatim prefix into a parallel session."
  (lispm-test-env
    (let* ((default-directory project)
           (orig (lispm-start)))
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "end_turn" (lispm-test--text "First answer."))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Second answer.")))))
      (lispm-tell orig "First question")
      (should (lispm-test--wait (lispm-test--idle-p orig)))
      (lispm-tell orig "Second question")
      (should (lispm-test--wait (lispm-test--idle-p orig)))
      (let* ((orig-buf (lispm-agent-buffer orig))
             (orig-file (buffer-file-name orig-buf))
             (orig-sys (alist-get 'system (car lispm-test--requests)))
             (fork (with-current-buffer orig-buf
                     (goto-char (point-min))
                     (should (search-forward "First answer." nil t))
                     (lispm-fork-at-point))))
        (should-not (eq fork orig))
        (should-not (equal (lispm-agent-id fork) (lispm-agent-id orig)))
        (should-not (eq (lispm-agent-name fork) (lispm-agent-name orig)))
        (should (eq (lispm-agent-role fork) (lispm-agent-role orig)))
        (should (equal (lispm-agent-root fork) (lispm-agent-root orig)))
        (should-not (lispm-agent-parent fork))
        (with-current-buffer (lispm-agent-buffer fork)
          (let ((kw (lispm-transcript-keywords))
                (text (buffer-string)))
            (should (equal (cdr (assoc "forked_from_id" kw)) (lispm-agent-id orig)))
            (should (equal (cdr (assoc "forked_from" kw)) (format "[[file:%s]]" orig-file)))
            (should (string-match-p "First question" text))
            (should (string-match-p "First answer\\." text))
            (should-not (string-match-p "Second question" text))
            (should-not (string-match-p "Second answer\\." text))
            (should (lispm-session-input-heading-p))))
        ;; Original session buffer is untouched.
        (with-current-buffer orig-buf
          (should (string-match-p "Second answer\\." (buffer-string))))
        ;; Fork runs independently with the exact shared prefix and system prompt.
        (setq lispm-test--requests nil)
        (push `(assistant@project
                ,(lispm-test--msg "end_turn" (lispm-test--text "Alternative answer.")))
              lispm-test--scripts)
        (lispm-tell fork "Alternative second question")
        (should (lispm-test--wait (lispm-test--idle-p fork)))
        (let* ((req (car lispm-test--requests))
               (msgs (alist-get 'messages req)))
          (should (equal (alist-get 'system req) orig-sys))
          (should (equal (mapcar (lambda (m) (alist-get 'role m)) msgs)
                         '("user" "assistant" "user")))
          (should (equal (alist-get 'text (aref (alist-get 'content (aref msgs 0)) 0))
                         "First question"))
          (should (equal (alist-get 'text (aref (alist-get 'content (aref msgs 2)) 0))
                         "Alternative second question")))))))

(ert-deftest lispm-test-fork-at-point-boundaries-and-ceiling ()
  "Forking handles header/User boundaries, preserves ceilings, and rejects non-sessions."
  (lispm-test-env
    (let* ((default-directory project)
           (orig (lispm-start))
           (ceiling '((read . auto) (write . deny) (shell . deny) (exec . deny))))
      (lispm-set-ceiling orig ceiling)
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "end_turn" (lispm-test--text "Reply one.")))))
      (lispm-tell orig "Prompt one")
      (should (lispm-test--wait (lispm-test--idle-p orig)))
      ;; Forking from the header before `* System' keeps `* System' and preserves ceiling.
      (let ((header-fork (with-current-buffer (lispm-agent-buffer orig)
                           (goto-char (point-min))
                           (lispm-fork-at-point))))
        (should (equal (lispm-agent-ceiling header-fork) ceiling))
        (with-current-buffer (lispm-agent-buffer header-fork)
          (should (equal (mapcar (lambda (s) (plist-get s :kind))
                                 (lispm-transcript-sections))
                         '(system user)))
          (should-not (string-match-p "Prompt one" (buffer-string)))))
      ;; Forking on a `* User' section does not append a duplicate `* User'.
      (let ((user-fork (with-current-buffer (lispm-agent-buffer orig)
                         (goto-char (point-min))
                         (should (search-forward "Prompt one" nil t))
                         (lispm-fork-at-point))))
        (with-current-buffer (lispm-agent-buffer user-fork)
          (should (equal (mapcar (lambda (s) (plist-get s :kind))
                                 (lispm-transcript-sections))
                         '(system user)))
          (should (string-match-p "Prompt one" (buffer-string)))
          (should-not (string-match-p "Reply one" (buffer-string)))))
      ;; Non-session buffers signal `user-error'.
      (with-temp-buffer
        (insert "* Not a session\nhello\n")
        (should-error (lispm-fork-at-point) :type 'user-error)))))

(ert-deftest lispm-test-fork-at-point-chat-ui ()
  "Forking from the chat buffer cuts at the message at point and exposes UI bindings."
  (lispm-test-env
    (let* ((default-directory project)
           (orig (lispm-start)))
      (should (assoc "fork" lispm-chat-commands))
      (should (eq (keymap-lookup lispm-chat-mode-map "C-c C-f") #'lispm-chat-fork-command))
      (should (eq (keymap-lookup lispm-session-mode-map "C-c C-x f") #'lispm-fork-at-point))
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "end_turn" (lispm-test--text "First chat reply."))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Second chat reply.")))))
      (lispm-tell orig "Chat prompt one")
      (should (lispm-test--wait (lispm-test--idle-p orig)))
      (lispm-tell orig "Chat prompt two")
      (should (lispm-test--wait (lispm-test--idle-p orig)))
      (let* ((chat (lispm-chat orig))
             (fork (with-current-buffer chat
                     (lispm-chat-redraw-now)
                     (goto-char (point-min))
                     (should (search-forward "First chat reply." nil t))
                     (should (integerp (get-text-property (1- (point)) 'lispm-section-pos)))
                     (lispm-fork-at-point))))
        (with-current-buffer (lispm-agent-buffer fork)
          (let ((text (buffer-string)))
            (should (string-match-p "Chat prompt one" text))
            (should (string-match-p "First chat reply\\." text))
            (should-not (string-match-p "Chat prompt two" text))
            (should-not (string-match-p "Second chat reply\\." text))))))))

(ert-deftest lispm-merkle-test-fork-session-groups-under-origin ()
  "Isolated Merkle forks group under their origin project in session lists and live buffers."
  (let* ((tmp (make-temp-file "lispm-merkle-origin-" t))
         (lispm-directory (file-name-as-directory (expand-file-name "lispm" tmp)))
         (origin (file-name-as-directory (expand-file-name "app" tmp)))
         (fork-id "20261226-000001-abcd")
         (ws (file-name-as-directory (lispm-merkle-workspace-path fork-id)))
         (file (expand-file-name "fork.org" tmp)))
    (unwind-protect
        (progn
          (make-directory origin t)
          (make-directory ws t)
          (with-temp-file file
            (insert (format "#+lispm_id: %s\n#+lispm_root: %s\n#+lispm_merkle_origin: %s\n#+lispm_title: app (fork)\n* User\nhi\n"
                            fork-id ws origin)))
          (let* ((desc (lispm-session-description file))
                 (asess (lispm--agent-session desc))
                 (orig-sess (list :agent 'lispm :id "20261226-000000-0000"
                                  :cwd origin :title "app (main)"
                                  :started 1.0 :time 1.0 :file file))
                 (live-buf (generate-new-buffer " *test-fork-live*")))
            (unwind-protect
                (progn
                  (should (equal (file-name-as-directory (plist-get desc :origin)) origin))
                  (should (equal (file-name-as-directory (plist-get asess :cwd)) origin))
                  ;; Live buffer rooted in the hidden fork workspace resolves to origin via :worktree.
                  (with-current-buffer live-buf
                    (setq default-directory ws
                          lispm-agents-buffer-agent 'lispm
                          lispm-agents-buffer-session-id fork-id))
                  (cl-letf (((symbol-function 'lispm-sessions) (lambda () (list desc))))
                    (clrhash lispm-agents-root-cache)
                    (let ((wt (lispm--merkle-worktree ws))
                          (groups (lispm-agents-group-by-directory (list orig-sess asess)
                                                                   (list live-buf))))
                      (should (equal (file-name-as-directory (plist-get wt :root)) origin))
                      (should (= (length groups) 1))
                      (should (equal (file-name-as-directory
                                      (expand-file-name (plist-get (car groups) :dir)))
                                     origin)))))
              (kill-buffer live-buf))))
      (delete-directory tmp t))))

(ert-deftest lispm-merkle-test-transcript-tab-and-org-display ()
  "Conversation | Transcript | Office tabs switch in-place and show Org Merkle badges."
  (lispm-test-env
    (let* ((default-directory project)
           (lispm-office-enabled t)
           (lispm-office-show-tabs t)
           (orig (lispm-start))
           (chat (lispm-chat orig))
           (sbuf (lispm-agent-buffer orig)))
      ;; Chat buffer shows Conversation | Transcript | Office tabs.
      (with-current-buffer chat
        (let ((row (lispm-office--header-line)))
          (should (text-property-any 0 (length row) 'lispm-office-tab 'conversation row))
          (should (text-property-any 0 (length row) 'lispm-office-tab 'transcript row))
          (should (text-property-any 0 (length row) 'lispm-office-tab 'office row))))
      ;; Transcript buffer has Org display polish + Merkle badge + 3-tab header.
      (with-current-buffer sbuf
        (should org-hide-emphasis-markers)
        (should org-hide-leading-stars)
        (should (equal org-ellipsis " ▾"))
        (let ((row (lispm-office--header-line)))
          (should (text-property-any 0 (length row) 'lispm-office-tab 'transcript row)))
        (goto-char (point-max))
        (insert "\n* Assistant\n:PROPERTIES:\n:TREE: 113970c5fdb604d34de905c5e90638854812f3b2\n:END:\n** Reply\nDone.\n")
        (lispm-session-refresh-display)
        (should (seq-some (lambda (ov)
                            (and (overlay-get ov 'lispm-merkle-badge)
                                 (string-match-p "113970c5" (overlay-get ov 'after-string))))
                          (overlays-in (point-min) (point-max))))))))

(ert-deftest lispm-merkle-test-new-session-tabs-in-dedicated-window ()
  "New sessions and Transcript round trips stay in their dedicated app window."
  (lispm-test-env
    (save-window-excursion
      (let* ((default-directory project)
             (lispm-interface 'chat)
             (lispm-office-enabled t)
             (lispm-office-show-tabs t)
             (agent (lispm-start))
             (chat (lispm-chat agent))
             (window (selected-window)))
        (switch-to-buffer chat)
        (set-window-dedicated-p window t)
        (unwind-protect
            (dolist (standing '(nil t))
              (setf (lispm-agent-standing agent) standing)
              (let ((old-id (lispm-agent-id agent))
                    (count (length (window-list))))
                (lispm-new-session)
                (setq agent lispm-chat-agent
                      chat (lispm-agent-view agent))
                (should-not (equal old-id (lispm-agent-id agent)))
                (should (= count (length (window-list))))
                ;; A second session exists, but must never become the tab target.
                (lispm-start)
                (dolist (via-command '(nil t))
                  (if via-command
                      (lispm-chat-transcript agent)
                    (let* ((row (lispm-office--header-line))
                           (idx (text-property-any 0 (length row)
                                                   'lispm-office-tab 'transcript row)))
                      (lispm-office--click-header-tab
                       (list 'mouse-1 (list window 'header-line '(0 . 0) 0
                                            (cons row idx))))))
                  (should (= count (length (window-list))))
                  (should (eq (window-buffer window) (lispm-agent-buffer agent)))
                  (should (eq (buffer-local-value 'lispm-session-agent
                                                   (window-buffer window)) agent))
                  (should (eq (window-dedicated-p window) t))
                  ;; Mouse dispatch restores the caller's current buffer.
                  (set-buffer (window-buffer window))
                  (lispm-office--switch-to-conversation)
                  (should (eq (window-buffer window) chat))
                  (should (eq lispm-chat-agent agent))
                  (should (= count (length (window-list))))
                  (should (eq (window-dedicated-p window) t)))))
          (set-window-dedicated-p window nil))))))

(ert-deftest lispm-merkle-test-office-tabs-bypass-host-display-policy ()
  "Transcript/Office/Conversation tabs never invoke workspace display actions."
  (lispm-test-env
    (save-window-excursion
      (let* ((default-directory project)
             (agent (lispm-start))
             (chat (lispm-chat agent))
             (window (selected-window))
             (count (length (window-list)))
             (lispm-agents-work-display-function
              (lambda (&rest _) (ert-fail "Tab invoked host workspace display")))
             (lispm-agents-show-function
              (lambda (&rest _) (ert-fail "Tab invoked session display"))))
        (switch-to-buffer chat)
        (set-window-dedicated-p window t)
        (let (office)
          (unwind-protect
              (dotimes (_ 2)
                (lispm-office--switch-to-transcript)
                (setq office (lispm-office--switch-to-office))
                (should (derived-mode-p 'lispm-office-mode))
                (should (= count (length (window-list))))
                (should (eq (window-dedicated-p window) t))
                (lispm-office--switch-to-transcript)
                (should (eq (current-buffer) (lispm-agent-buffer agent)))
                (setq office (lispm-office--switch-to-office))
                (lispm-office--switch-to-conversation)
                (should (eq (current-buffer) chat))
                (should (= count (length (window-list))))
                (should (eq (window-dedicated-p window) t)))
            (set-window-dedicated-p window nil)
            (when (buffer-live-p office) (kill-buffer office)))))))

(ert-deftest lispm-merkle-test-office-tabs-prefer-origin-over-selected-desk ()
  "A different selected desk must not hijack peer session tabs."
  (lispm-test-env
    (save-window-excursion
      (let* ((default-directory project)
             (agent (lispm-start))
             (chat (lispm-chat agent))
             (other (lispm-start))
             (other-chat (lispm-chat other)))
        (switch-to-buffer chat)
        (let ((office (lispm-office--switch-to-office)))
          (unwind-protect
              (progn
                (with-current-buffer office
                  (setq lispm-office--selected 'other-desk))
                (cl-letf (((symbol-function 'lispm-office-scope-conversation-buffer)
                           (lambda (&rest _) other-chat)))
                  (should (eq (lispm-office--transcript-agent) agent))
                  (lispm-office--switch-to-conversation)
                  (should (eq (current-buffer) chat))
                  (lispm-office--switch-to-office)
                  (lispm-office--switch-to-transcript)
                  (should (eq lispm-session-agent agent))))
            (when (buffer-live-p office) (kill-buffer office))))))))

(ert-deftest lispm-merkle-test-transcript-tab-skips-roster-for-origin ()
  "Known Office origins avoid roster work even during header redisplay."
  (lispm-test-env
    (save-window-excursion
      (let* ((default-directory project)
             (agent (lispm-start))
             (chat (lispm-chat agent)))
        (switch-to-buffer chat)
        (let ((office (lispm-office--switch-to-office)))
          (unwind-protect
              (cl-letf (((symbol-function 'lispm-office-scope-records)
                         (lambda (&rest _) (ert-fail "Unnecessary roster scan"))))
                (should (eq (lispm-office--transcript-agent) agent)))
            (when (buffer-live-p office) (kill-buffer office)))))))))

(ert-deftest lispm-merkle-test-transcript-tab-caches-unchanged-display ()
  "Repeated view refreshes scan once, then invalidate on edits or clear."
  (with-temp-buffer
    (org-mode)
    (setq-local lispm-session-mode t)
    (let ((calls 0) (noninteractive t))
      (cl-letf (((symbol-function 'lispm-session-refresh-merkle-badges)
                 (lambda () (setq calls (1+ calls)))))
        (lispm-session-refresh-display)
        (lispm-session-refresh-display)
        (should (= calls 1))
        (insert "* User\nChange\n")
        (lispm-session-refresh-display)
        (should (= calls 2))
        (lispm-session-clear-merkle-badges)
        (lispm-session-refresh-display)
        (should (= calls 3))))))

(ert-deftest lispm-merkle-test-dag-parallel-nested-and-crisscross ()
  "Commit DAG handles parallel branches, nested forks, criss-cross syncs, and Org * Merge."
  (lispm-test-env
    (let* ((default-directory project)
           (lispm-merkle-auto-snapshot t)
           (app (expand-file-name "app.py" project)))
      (with-temp-file app
        (insert "def a():\n    return 1\n\n\ndef b():\n    return 2\n\n\ndef c():\n    return 3\n"))
      (let ((orig (lispm-start)))
        (setq lispm-test--scripts
              `((assistant@project
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Base ready.")))))
        (lispm-tell orig "Inspect app.py")
        (should (lispm-test--wait (lambda ()
                                    (and (funcall (lispm-test--idle-p orig))
                                         (not (lispm-merkle-busy-p orig))))))
        ;; 1. Parallel forks A and B from main's Turn 1.
        (let* ((fork-a (with-current-buffer (lispm-agent-buffer orig)
                         (goto-char (point-max))
                         (lispm-fork-at-point nil t)))
               (fork-b (with-current-buffer (lispm-agent-buffer orig)
                         (goto-char (point-max))
                         (lispm-fork-at-point nil t))))
          ;; Edit a() in fork-a, b() in fork-b.
          (with-temp-file (expand-file-name "app.py" (lispm-agent-root fork-a))
            (insert "def a():\n    return 10\n\n\ndef b():\n    return 2\n\n\ndef c():\n    return 3\n"))
          (with-temp-file (expand-file-name "app.py" (lispm-agent-root fork-b))
            (insert "def a():\n    return 1\n\n\ndef b():\n    return 20\n\n\ndef c():\n    return 3\n"))
          ;; 2. Nested fork C branched from fork-a (main -> fork-a -> fork-c) edits c().
          (let* ((fork-c (with-current-buffer (lispm-agent-buffer fork-a)
                           (goto-char (point-max))
                           (lispm-fork-at-point nil t))))
            (with-temp-file (expand-file-name "app.py" (lispm-agent-root fork-c))
              (insert "def a():\n    return 10\n\n\ndef b():\n    return 2\n\n\ndef c():\n    return 30\n"))
            ;; Merge nested fork-c -> fork-a (branch-to-branch DAG merge).
            (let ((r-ca (lispm-fork-merge fork-c nil fork-a)))
              (should (eq (plist-get r-ca :status) 'merged))
              (should (= (length (plist-get r-ca :parents)) 2)))
            ;; 3. Criss-cross sync: fork-a -> fork-b (keep workspace), then fork-b -> fork-a!
            (let ((r-ab (lispm-fork-merge fork-a t fork-b)))
              (should (eq (plist-get r-ab :status) 'merged))
              (should (= (length (plist-get r-ab :parents)) 2)))
            (let ((r-ba (lispm-fork-merge fork-b t fork-a)))
              (should (memq (plist-get r-ba :status) '(merged no-changes))))
            ;; 4. Final merge of fork-a back into main: main gets a=10, b=20, c=30 AND * Merge Org node!
            (let ((r-am (lispm-fork-merge fork-a)))
              (should (eq (plist-get r-am :status) 'merged))
              (should (= (length (plist-get r-am :parents)) 2))
              (let ((final-text (with-temp-buffer (insert-file-contents app) (buffer-string))))
                (should (string-match-p "return 10" final-text))
                (should (string-match-p "return 20" final-text))
                (should (string-match-p "return 30" final-text)))
              (with-current-buffer (lispm-agent-buffer orig)
                (should (string-match-p "^\\* Merge$" (buffer-string)))
                (should (string-match-p ":PARENTS:" (buffer-string))))
              ;; Graph visualizes the multi-branch DAG.
              (let ((graph (lispm-fork-graph orig)))
                (should (stringp graph))
                (should (string-match-p "merkle merge" graph))))))))))

(ert-deftest lispm-merkle-test-dag-conflict-markers-and-finalize ()
  "DAG merge can write conflict markers and finalize a 2-parent merge commit once resolved."
  (lispm-test-env
    (let* ((store (lispm-merkle-store-directory project))
           (dir-a (expand-file-name "a" tmp))
           (dir-b (expand-file-name "b" tmp)))
      (make-directory dir-a t)
      (make-directory dir-b t)
      (with-temp-file (expand-file-name "x.txt" dir-a) (insert "base\n"))
      (with-temp-file (expand-file-name "x.txt" dir-b) (insert "base\n"))
      (let* ((base-tree (lispm-merkle-snapshot dir-a store))
             (base-commit (lispm-merkle-dag-commit store base-tree nil "refs/merkle/heads/base" "base")))
        (with-temp-file (expand-file-name "x.txt" dir-a) (insert "from-a\n"))
        (with-temp-file (expand-file-name "x.txt" dir-b) (insert "from-b\n"))
        (let ((res (lispm-merkle-dag-merge store dir-b dir-a
                                           base-commit base-commit
                                           "refs/merkle/heads/b" "refs/merkle/heads/a"
                                           t)))
          (should (eq (plist-get res :status) 'conflict-markers))
          (should (member "x.txt" (plist-get res :conflicts)))
          (let ((marked (with-temp-buffer
                          (insert-file-contents (expand-file-name "x.txt" dir-a))
                          (buffer-string))))
            (should (string-match-p "<<<<<<<" marked))
            (should (string-match-p "from-a" marked))
            (should (string-match-p "from-b" marked)))
          ;; Resolve conflict and finalize 2-parent merge commit.
          (with-temp-file (expand-file-name "x.txt" dir-a) (insert "from-a + from-b\n"))
          (let ((fin (lispm-merkle-dag-finalize-merge
                      store dir-a (plist-get res :parents) "refs/merkle/heads/a")))
            (should (eq (plist-get fin :status) 'merged))
            (should (= (length (lispm-merkle-dag-parents store (plist-get fin :commit))) 2))))))))

(ert-deftest lispm-merkle-test-gc-on-archive-delete-merge-and-prune ()
  "Merkle refs and hidden workspaces are cleaned up on merge, archive, delete, and prune."
  (lispm-test-env
    (let* ((default-directory project)
           (lispm-merkle-auto-snapshot t)
           (app (expand-file-name "app.py" project)))
      (with-temp-file app (insert "def f():\n    return 1\n"))
      (let ((orig (lispm-start)))
        (setq lispm-test--scripts
              `((assistant@project
                 ,(lispm-test--msg "end_turn" (lispm-test--text "Initial.")))))
        (lispm-tell orig "Read app.py")
        (should (lispm-test--wait (lambda ()
                                    (and (funcall (lispm-test--idle-p orig))
                                         (not (lispm-merkle-busy-p orig))))))
        (let* ((store (lispm-merkle-store-directory project))
               ;; 1. Fork A: merged back -> heads/ and forks/ unpinned, workspace deleted.
               (fork-a (with-current-buffer (lispm-agent-buffer orig)
                         (goto-char (point-max))
                         (lispm-fork-at-point nil t)))
               (id-a (lispm-agent-id fork-a))
               (ws-a (lispm-agent-root fork-a))
               ;; 2. Fork B: archived when not live -> refs & workspace cleaned up.
               (fork-b (with-current-buffer (lispm-agent-buffer orig)
                         (goto-char (point-max))
                         (lispm-fork-at-point nil t)))
               (id-b (lispm-agent-id fork-b))
               (ws-b (lispm-agent-root fork-b))
               (file-b (buffer-file-name (lispm-agent-buffer fork-b)))
               ;; 3. Fork C: deleted -> refs & workspace cleaned up.
               (fork-c (with-current-buffer (lispm-agent-buffer orig)
                         (goto-char (point-max))
                         (lispm-fork-at-point nil t)))
               (id-c (lispm-agent-id fork-c))
               (ws-c (lispm-agent-root fork-c))
               (file-c (buffer-file-name (lispm-agent-buffer fork-c)))
               ;; 4. Fork D: abandoned orphan workspace -> cleaned by prune(0).
               (fork-d (with-current-buffer (lispm-agent-buffer orig)
                         (goto-char (point-max))
                         (lispm-fork-at-point nil t)))
               (id-d (lispm-agent-id fork-d))
               (ws-d (lispm-agent-root fork-d)))
          ;; Merge A into main.
          (with-temp-file (expand-file-name "app.py" ws-a) (insert "def f():\n    return 2\n"))
          (should (eq (plist-get (lispm-fork-merge fork-a) :status) 'merged))
          (should-not (file-exists-p ws-a))
          (should-not (lispm-merkle-dag-resolve-ref store (format "refs/merkle/heads/%s" id-a)))
          (should-not (lispm-merkle-dag-resolve-ref store (format "refs/merkle/forks/%s" id-a)))
          ;; Archive B (after closing live session buffer).
          (kill-buffer (lispm-agent-buffer fork-b))
          (lispm--merkle-on-session-archived
           (list :agent 'lispm :id id-b :cwd project :file file-b) t)
          (should-not (file-exists-p ws-b))
          (should-not (lispm-merkle-dag-resolve-ref store (format "refs/merkle/heads/%s" id-b)))
          (should-not (lispm-merkle-dag-resolve-ref store (format "refs/merkle/forks/%s" id-b)))
          ;; Delete C.
          (kill-buffer (lispm-agent-buffer fork-c))
          (lispm--merkle-on-session-deleted
           (list :agent 'lispm :id id-c :cwd project :file file-c))
          (should-not (file-exists-p ws-c))
          (should-not (lispm-merkle-dag-resolve-ref store (format "refs/merkle/heads/%s" id-c)))
          (should-not (lispm-merkle-dag-resolve-ref store (format "refs/merkle/forks/%s" id-c)))
          ;; Prune orphan D (not in live-ids).
          (kill-buffer (lispm-agent-buffer fork-d))
          (let ((pres (lispm-merkle-dag-prune store (list (lispm-agent-id orig)) 0)))
            (should (>= (plist-get pres :workspaces-removed) 1))
            (should-not (file-exists-p ws-d))
            (should-not (lispm-merkle-dag-resolve-ref store (format "refs/merkle/heads/%s" id-d)))))))))

(ert-deftest lispm-merkle-test-context-menu-fork ()
  "Right-click context menu in Conversation and Transcript exposes fork-from-here actions."
  (lispm-test-env
    (let* ((default-directory project)
           (orig (lispm-start)))
      (setq lispm-test--scripts
            `((assistant@project
               ,(lispm-test--msg "end_turn" (lispm-test--text "First reply."))
               ,(lispm-test--msg "end_turn" (lispm-test--text "Second reply.")))))
      (lispm-tell orig "Prompt one")
      (should (lispm-test--wait (lispm-test--idle-p orig)))
      (lispm-tell orig "Prompt two")
      (should (lispm-test--wait (lispm-test--idle-p orig)))
      ;; Conversation context menu on first reply.
      (with-current-buffer (lispm-chat orig)
        (lispm-chat-redraw-now)
        (goto-char (point-min))
        (should (search-forward "First reply." nil t))
        (let* ((click (list 'mouse-3 (list (selected-window) (1- (point)) '(0 . 0) 0)))
               (menu (lispm-chat-context-menu (make-sparse-keymap) click)))
          (should (lookup-key menu [lispm-chat-fork-here]))
          (should (lookup-key menu [lispm-chat-fork-here-isolated]))))
      ;; Transcript context menu on first Assistant heading.
      (with-current-buffer (lispm-agent-buffer orig)
        (goto-char (point-min))
        (should (search-forward "First reply." nil t))
        (let* ((click (list 'mouse-3 (list (selected-window) (point) '(0 . 0) 0)))
               (menu (lispm-session-context-menu (make-sparse-keymap) click)))
          (should (lookup-key menu [lispm-session-fork-here]))
          (should (lookup-key menu [lispm-session-fork-here-isolated]))))
      ;; `/fork 1' and `/fork 1 isolated' slice precisely to Turn 1 even from bottom prompt.
      (let* ((fork1 (with-current-buffer (lispm-chat orig)
                      (goto-char (point-max))
                      (lispm-chat-fork orig "1"))))
        (with-current-buffer (lispm-agent-buffer fork1)
          (should (string-match-p "First reply\\." (buffer-string)))
          (should-not (string-match-p "Second reply\\." (buffer-string))))))))

(ert-deftest lispm-merkle-test-kernel-routing-and-git-fallback ()
  "Routes to `lispm-kernel' when live with `:merkle-tree', falling back to git otherwise."
  (lispm-test-env
    (let ((dir (file-name-as-directory (expand-file-name "proj" tmp))))
      (make-directory dir t)
      (lispm-merkle-test--write (expand-file-name "a.txt" dir) "hello\n")
      ;; 1. Without a live kernel, falls back to bare `merkle.git'.
      (let ((lispm-merkle-backend 'auto)
            (lispm-merkle-kernel-runtime-function (lambda (&optional _d) nil)))
        (should-not (lispm-merkle-kernel-active-p dir))
        (let ((store (lispm-merkle-store-directory dir)))
          (should (equal (file-name-nondirectory store) "merkle.git"))
          (should (= 40 (length (lispm-merkle-snapshot dir store))))))
      ;; 2. With a live kernel advertising `:merkle-tree', routes through kernel channel.
      (let* ((fake-oid (make-string 64 ?a))
             (seen-jobs nil)
             (lispm-merkle-backend 'auto)
             (lispm-merkle-kernel-runtime-function (lambda (&optional _d) :fake-rt)))
        (cl-letf (((symbol-function 'lispm-kernel-live-p) (lambda (rt) (eq rt :fake-rt)))
                  ((symbol-function 'lispm-kernel-feature-p)
                   (lambda (rt feat) (and (eq rt :fake-rt) (eq feat :merkle-tree))))
                  ((symbol-function 'lispm-kernel-dispatch) (lambda (_rt) nil))
                  ((symbol-function 'lispm-kernel-submit)
                   (lambda (_rt job payload &rest opts)
                     (push (cons job payload) seen-jobs)
                     (let ((cb (plist-get opts :on-result)))
                       (pcase job
                         ('merkle-snapshot (funcall cb 'success (list :tree fake-oid)))
                         ('merkle-diff (funcall cb 'success (list (list :diff "+ok\n"))))
                         ('merkle-release (funcall cb 'success (list :released t)))
                         ('merkle-gc (funcall cb 'success (list :live 1 :deleted 0 :bytes-freed 0)))
                         ('merkle-graph (funcall cb 'success (list :graph "* aaaaaaaa init\n"))))))))
          (should (lispm-merkle-kernel-active-p dir))
          (let ((store (lispm-merkle-store-directory dir)))
            (should (equal (file-name-nondirectory store) "merkle"))
            (should (equal fake-oid (lispm-merkle-snapshot dir store)))
            (should-not (file-exists-p (expand-file-name "HEAD" store)))
            (should (equal "+ok\n" (lispm-merkle-diff store fake-oid fake-oid)))
            (should (lispm-merkle-unpin-ref store "refs/merkle/heads/s1"))
            (should (equal '(:live 1 :deleted 0 :bytes-freed 0) (lispm-merkle-gc store)))
            (should (string-match-p "aaaaaaaa" (lispm-merkle-dag-graph store)))
            (should (equal '(merkle-graph merkle-gc merkle-release merkle-diff merkle-snapshot)
                           (mapcar #'car seen-jobs)))))))))

(ert-deftest lispm-merkle-test-real-kernel-roundtrip ()
  "End-to-end Merkle snapshot, materialize, diff, DAG merge, and GC via real SBCL kernel."
  (let ((prog (or (getenv "LISPM_KERNEL_PROGRAM")
                  (let ((cand (expand-file-name "../.worktrees/lispm-kernel-merkle/build/lispm-kernel"
                                                default-directory)))
                    (and (file-executable-p cand) cand)))))
    (unless (and prog (file-executable-p prog) (require 'lispm-kernel nil t))
      (ert-skip "No live lispm-kernel binary with :merkle-tree available"))
    (lispm-test-env
      (let* ((rt (lispm-kernel-start prog))
             (deadline (+ (float-time) 10)))
        (unwind-protect
            (progn
              (while (and (not (lispm-kernel-runtime-hello rt)) (< (float-time) deadline))
                (accept-process-output nil 0.005)
                (lispm-kernel-dispatch rt))
              (unless (lispm-kernel-feature-p rt :merkle-tree)
                (ert-skip "Kernel binary does not advertise :merkle-tree"))
              (let* ((lispm-merkle-backend 'auto)
                     (lispm-merkle-kernel-runtime-function (lambda (&optional _d) rt))
                     (lispm-workspace-directory (file-name-as-directory (expand-file-name "ws" tmp)))
                     (main-dir (file-name-as-directory (expand-file-name "main" tmp)))
                     (fork-dir (lispm-merkle-workspace-path "kfork"))
                     (store (lispm-merkle-store-directory main-dir)))
                (make-directory main-dir t)
                (lispm-merkle-test--write (expand-file-name "notes.txt" main-dir)
                                          "line1\nline2\nline3\n")
                (should (equal (file-name-nondirectory store) "merkle"))
                (let* ((c0 (lispm-merkle-kernel-commit store main-dir nil "refs/merkle/heads/main" "root"))
                       (root-commit (plist-get c0 :commit))
                       (root-tree (plist-get c0 :tree)))
                  (should (= 64 (length root-tree)))
                  (should-not (file-exists-p (expand-file-name "HEAD" store)))
                  (lispm-merkle-materialize store root-tree fork-dir)
                  (lispm-merkle-test--write (expand-file-name "notes.txt" main-dir)
                                            "MAIN1\nline2\nline3\n")
                  (lispm-merkle-test--write (expand-file-name "notes.txt" fork-dir)
                                            "line1\nline2\nFORK3\n")
                  (lispm-merkle-test--write (expand-file-name "extra.txt" fork-dir) "from fork\n")
                  (let* ((fork-tree (lispm-merkle-snapshot fork-dir store))
                         (diff (lispm-merkle-diff store root-tree fork-tree))
                         (mres (lispm-merkle-dag-merge
                                store fork-dir main-dir root-commit root-commit
                                "refs/merkle/heads/kfork" "refs/merkle/heads/main")))
                    (should (string-match-p "\\+FORK3" diff))
                    (should (eq 'merged (plist-get mres :status)))
                    (should (file-exists-p (expand-file-name "extra.txt" main-dir)))
                    (let ((merged (lispm-merkle-test--read (expand-file-name "notes.txt" main-dir))))
                      (should (string-match-p "MAIN1" merged))
                      (should (string-match-p "FORK3" merged)))
                    (should (string-match-p "\\*M" (lispm-merkle-dag-graph store)))
                    (should (plist-get (lispm-merkle-gc store) :live))))))
          (lispm-kernel-stop rt))))))

(provide 'lispm-merkle-test)
;;; lispm-merkle-test.el ends here
