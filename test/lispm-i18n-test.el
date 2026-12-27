;;; lispm-i18n-test.el --- Tests for i18n message catalogs and translations  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Tests for i18n message catalogs and translations.

;;; Code:

(require 'lispm-test-helpers)

;;;; The language LispM speaks

(defun lispm-test--source-files ()
  "Return LispM Agent's Lisp files."
  (directory-files (expand-file-name "../lisp" lispm-test--dir) t "\\.el\\'"))

(defun lispm-test--messages ()
  "Return the messages LispM Agent's code gives to translate; see
`lispm-kit-i18n-messages'."
  (lispm-kit-i18n-messages (lispm-test--source-files)
                           :tr 'lispm-tr :tr-n 'lispm-tr-n :tr-in 'lispm-tr-in
                           :tr-noop 'lispm-tr-noop :format-time 'lispm-format-time))

(ert-deftest lispm-test-i18n-translates-every-message ()
  "Every language but English translates every message the code gives,
a plural in as many forms as the language has; no catalog holds a
message the code no longer gives, and each says its language's name."
  (let ((messages (lispm-test--messages)))
    (should (> (hash-table-count messages) 300))
    (should-not (lispm-kit-i18n-problems 'lispm messages '(nameless stale missing)))))

(ert-deftest lispm-test-i18n-keeps-arguments ()
  "A translation takes the arguments its message takes, in any order; a
time format, its own."
  (should-not (lispm-kit-i18n-problems 'lispm (lispm-test--messages) '(arguments))))

(ert-deftest lispm-test-i18n-english-spelling ()
  "The code's English spells as Britain does: American English changes
every message spelled so, and British English every one spelled the
American way; neither keeps the other's spelling."
  (should-not (lispm-kit-i18n-problems 'lispm (lispm-test--messages)
                                       '(spelled-as-written spelling))))

(defmacro lispm-test--in-french (&rest body)
  "Run BODY speaking French, from a catalog of the test's own."
  (declare (indent 0))
  `(let ((lispm-kit-i18n--catalogs nil)
         (lispm-language 'fr))
     (cl-letf (((symbol-function 'lispm-kit-i18n-read-catalog)
                (lambda (_domain _language)
                  (let ((table (make-hash-table :test #'equal)))
                    (puthash "Step %d of %d" "Étape %1$d sur %2$d" table)
                    (puthash "%d item" '("%d élément" "%d éléments") table)
                    (puthash (lispm-kit-i18n-key "Open" "state") "Ouvert" table)
                    (puthash "Open" "Ouvrir" table)
                    (puthash (lispm-kit-i18n-key "Low" "sandbox level") "Faible" table)
                    (puthash "no sandbox" "aucun bac à sable" table)
                    (puthash "No agent named %s" "Aucun agent nommé %s" table)
                    (puthash "Welcome to %s!" "Bienvenue dans %s !" table)
                    (puthash "Agent" "Agente" table)
                    (list :name "Français" :messages table)))))
       ,@body)))

(ert-deftest lispm-test-i18n-translates ()
  "A message shows in the language spoken, formatted, as written where
the catalog lacks it; a plural takes the language's form for the count;
a message said in a context is looked up in it; in English, as written."
  (lispm-test--in-french
    (should (equal (lispm-tr "Step %d of %d" 2 3) "Étape 2 sur 3"))
    (should (equal (lispm-tr "Not in the catalog") "Not in the catalog"))
    (should (equal (lispm-tr "%d%% done" 5) "5% done"))
    (should (equal (lispm-tr "Open") "Ouvrir"))
    (should (equal (lispm-tr-in "state" "Open") "Ouvert"))
    (should (equal (lispm-tr (lispm-tr-noop "Open" "state")) "Ouvert"))
    (should (equal (mapcar (lambda (n) (lispm-tr-n "%d item" "%d items" n)) '(0 1 2))
                   '("0 élément" "1 élément" "2 éléments")))
    (should (equal (lispm-tr-n "%d page" "%d pages" 0) "0 pages"))
    (should (equal (lispm-language-name 'fr) "Français"))
    (should (equal (lispm-in-english (lispm-tr "Open")) "Open"))
    (should (equal (string-match "b" "abc") 1))
    (lispm-tr "Open")
    (should (equal (match-beginning 0) 1))))

(ert-deftest lispm-test-i18n-language ()
  "The language spoken is `lispm-language', else that of the program LispM
runs in, else the computer's: the first of its preferred languages LispM
speaks, Chinese by script, else by region, English American in the
United States, else British, American English when none is spoken."
  (should (equal (mapcar #'lispm-i18n-language-of
                         '("zh-Hant-HK" "zh-Hans-HK" "zh-TW" "zh_HK.UTF-8" "zh-CN" "zh" "en" "en-US"
                           "en_US.UTF-8" "en-HK" "en-GB" "fr-CA" "de_CH" "ja-JP" "ko-KR" "C"))
                 '(zh-Hant zh-Hans zh-Hant zh-Hant zh-Hans zh-Hans en-US en-US
                   en-US en-GB en-GB fr de ja nil nil)))
  (let ((lispm-kit-i18n--system-languages '("yue-Hant-HK" "ja-HK" "en-US"))
        (lispm-kit-i18n--system-language '(unread)))
    (should (eq (lispm-system-language) 'ja)))
  (let ((lispm-kit-i18n--system-languages '("ko-KR"))
        (lispm-kit-i18n--system-language '(unread)))
    (should (eq (lispm-system-language) 'en-US)))
  (let ((lispm-kit-i18n--system-languages '("zh-Hant-TW"))
        (lispm-kit-i18n--system-language '(unread))
        (lispm-language nil))
    (should (eq (lispm-current-language) 'zh-Hant))
    (let ((lispm-language-functions (list #'ignore (lambda () 'de))))
      (should (eq (lispm-current-language) 'de))
      (let ((lispm-language 'fr))
        (should (eq (lispm-current-language) 'fr))))
    ;; A program's language LispM Agent does not speak is not followed.
    (let ((lispm-language-functions (list (lambda () 'en))))
      (should (eq (lispm-current-language) 'zh-Hant)))))

(ert-deftest lispm-test-i18n-language-changed ()
  "Setting `lispm-language' runs `lispm-language-changed-hook' once the
command ends, when the language spoken changes; so does a program saying
its language changed, unless `lispm-language' chooses one."
  (let ((lispm-language 'en)
        (lispm-language-changed-hook nil)
        (lispm-kit-i18n--system-languages '("ja-JP"))
        (lispm-kit-i18n--system-language '(unread))
        (drawn 0))
    (add-hook 'lispm-language-changed-hook (lambda () (setq drawn (1+ drawn))))
    (unwind-protect
        (progn
          (setq lispm-language 'de)
          (should (lispm-test--wait (lambda () (= drawn 1)) 1))
          (setq lispm-language 'de)
          (accept-process-output nil 0.05)
          (should (= drawn 1))
          (lispm-language-changed)
          (should (= drawn 1))
          (setq lispm-language nil)
          (should (lispm-test--wait (lambda () (= drawn 2)) 1))
          (lispm-language-changed)
          (should (= drawn 3)))
      (setq lispm-language 'en))))

(ert-deftest lispm-test-knows-no-desktop ()
  "LispM Agent stands alone: no file of lisp/ names LispM Desktop's code,
which hooks into the agents' instead."
  (dolist (file (directory-files (expand-file-name "../lisp" lispm-test--dir) t "\\.el\\'"))
    (with-temp-buffer
      (insert-file-contents file)
      (should-not (and (re-search-forward "lispm-desktop\\|platinum" nil t)
                       (format "%s:%d" (file-name-nondirectory file) (line-number-at-pos)))))))

(ert-deftest lispm-test-i18n-sandbox-levels ()
  "The sandbox levels are named and described in the language spoken, and
read back by either name."
  (lispm-test--in-french
    (should (equal (lispm-sandbox-level-name 'low) "Faible"))
    (should (equal (lispm-sandbox-level-name 'high) "High"))
    (should (equal (lispm-sandbox-level-description 'none) "aucun bac à sable"))
    (should (eq (lispm-sandbox-level-named "faible") 'low))
    (should (eq (lispm-sandbox-level-named "low") 'low))
    (should (eq (lispm-sandbox-level-named "High") 'high))
    (should-not (lispm-sandbox-level-named "Strict"))))

(ert-deftest lispm-test-i18n-models-read-english ()
  "What a model reads stays English in another language: a tool's result,
the error of a function it shares with the user's commands, the
inspector's text; the user is told in the language spoken."
  (lispm-test-env
    (lispm-test--in-french
      (let ((agent (lispm-defagent tester :root project)))
        (should (equal (cdr (should-error (lispm-get-agent "nobody") :type 'user-error))
                       '("Aucun agent nommé nobody")))
        (should (equal (lispm-test--call agent "inspect_agent" '((agent . "nobody")))
                       '("No agent named nobody; list_agents shows them" . t)))
        (lispm-register-tool
         (lispm-tool--create :name "lispm_test_ask" :description "Ask for an agent." :params nil
                             :function (lambda () (lispm-get-agent "nobody"))))
        (unwind-protect
            (should (equal (lispm-test--call agent "lispm_test_ask" nil)
                           '("No agent named nobody" . t)))
          (remhash "lispm_test_ask" lispm-tools--registry))
        (should (string-prefix-p "# Agent\n" (lispm-inspect-text agent)))))))

(ert-deftest lispm-test-i18n-chat ()
  "The chat speaks the language spoken, and again once it changes."
  (lispm-test-env
    (let* ((agent (lispm-defagent tester :root project))
           (chat (lispm-chat agent)))
      (should (string-match-p "Welcome to LispM!" (lispm-test--chat-text chat)))
      (lispm-test--in-french
        (lispm-chat--draw-all-again)
        (should (string-match-p "Bienvenue dans LispM !" (lispm-test--chat-text chat))))
      (lispm-chat--draw-all-again)
      (should (string-match-p "Welcome to LispM!" (lispm-test--chat-text chat))))))

(defun lispm-test-report-catalogs ()
  "Print, for each language, the messages its catalog lacks and those it
holds no longer.  Run with `make i18n'."
  (lispm-kit-i18n-report 'lispm (lispm-test--messages)))

(provide 'lispm-i18n-test)
;;; lispm-i18n-test.el ends here
