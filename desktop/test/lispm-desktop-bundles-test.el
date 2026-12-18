;;; lispm-desktop-bundles-test.el --- Tests for .lapp application bundles  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests for Phase 1 `.lapp' application bundle discovery, manifest
;; parsing (`Info.eld' and `Info.json'), path confinement, compatibility
;; checks, trust gating, lazy launch, and desktop registration.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-bundles)

(defmacro lispm-desktop-bundles-test--with-sandbox (dir-var &rest body)
  "Bind DIR-VAR to a fresh temporary directory and clean up after BODY."
  (declare (indent 1) (debug (symbolp body)))
  `(let ((,dir-var (make-temp-file "lispm-bundles-test-" t))
         (lispm-desktop-bundle-directories nil)
         (lispm-desktop-bundle-data-root nil)
         (lispm-desktop-bundle-trusted nil)
         (lispm-desktop-bundles--registry nil)
         (lispm-desktop-bundles--errors nil)
         (lispm-desktop-bundles--registered-ids nil)
         (lispm-desktop-bundles--loaded nil))
     (unwind-protect
         (progn
           (setq lispm-desktop-bundle-directories
                 (list (expand-file-name "Applications/" ,dir-var))
                 lispm-desktop-bundle-data-root
                 (expand-file-name "Application Support/" ,dir-var))
           (make-directory (car lispm-desktop-bundle-directories) t)
           ,@body)
       (delete-directory ,dir-var t))))

(defun lispm-desktop-bundles-test--write-file (path content)
  "Write CONTENT to PATH, creating parent directories as needed."
  (make-directory (file-name-directory path) t)
  (with-temp-file path
    (insert content)))

(cl-defun lispm-desktop-bundles-test--make-bundle
    (parent name &key eld json main-content icon-content)
  "Create a `.lapp' directory named NAME under PARENT and return its path."
  (let ((bundle-dir (expand-file-name name parent)))
    (make-directory (expand-file-name "Contents" bundle-dir) t)
    (when eld
      (lispm-desktop-bundles-test--write-file
       (expand-file-name "Info.eld" bundle-dir) eld))
    (when json
      (lispm-desktop-bundles-test--write-file
       (expand-file-name "Info.json" bundle-dir) json))
    (when main-content
      (lispm-desktop-bundles-test--write-file
       (expand-file-name "Contents/main.el" bundle-dir) main-content))
    (when icon-content
      (lispm-desktop-bundles-test--write-file
       (expand-file-name "Resources/icon.svg" bundle-dir) icon-content))
    bundle-dir))

(ert-deftest lispm-desktop-bundles-reads-info-eld-manifest ()
  "Valid Info.eld bundle is parsed into a structured descriptor."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((apps-dir (car lispm-desktop-bundle-directories))
           (dir (lispm-desktop-bundles-test--make-bundle
                 apps-dir "Studio.lapp"
                 :eld ";; -*- lisp-data -*-
                       (:manifest-version 1
                        :name \"Developer Studio\"
                        :identifier \"org.example.studio\"
                        :version \"1.0.0\"
                        :entrypoint \"Contents/main.el\"
                        :launcher studio-open
                        :icon \"Resources/icon.svg\"
                        :description \"IDE for LispM\"
                        :runtime (:emacs \">=30.1\")
                        :platforms (darwin gnu/linux))
                       ;; trailing comment"
                 :main-content "(defun studio-open () 'ok)"
                 :icon-content "<svg/>"))
           (bundle (lispm-desktop-bundle-read dir)))
      (should (lispm-desktop-bundle-p bundle))
      (should (eq (lispm-desktop-bundle-manifest-format bundle) 'eld))
      (should (equal (lispm-desktop-bundle-name bundle) "Developer Studio"))
      (should (equal (lispm-desktop-bundle-identifier bundle) "org.example.studio"))
      (should (eq (lispm-desktop-bundle-id bundle) 'bundle:org.example.studio))
      (should (eq (lispm-desktop-bundle-launcher bundle) 'studio-open))
      (should (equal (lispm-desktop-bundle-min-emacs bundle) "30.1"))
      (should (equal (lispm-desktop-bundle-platforms bundle) '(darwin gnu/linux)))
      (should (string-suffix-p "/org.example.studio/"
                               (lispm-desktop-bundle-data-dir bundle))))))

(ert-deftest lispm-desktop-bundles-reads-info-json-manifest ()
  "RFC-compatible Info.json manifest is normalized and validated."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((apps-dir (car lispm-desktop-bundle-directories))
           (dir (lispm-desktop-bundles-test--make-bundle
                 apps-dir "DevStudio.lapp"
                 :json "{
                          \"manifest_version\": 1,
                          \"name\": \"Developer Studio\",
                          \"identifier\": \"org.example.developerstudio\",
                          \"version\": \"0.9.0-preview\",
                          \"entrypoint\": \"Contents/main.el\",
                          \"launcher\": \"developer-studio\",
                          \"icon\": \"Resources/icon.svg\",
                          \"runtime\": {\"emacs\": \">=30.1\"},
                          \"platforms\": [\"darwin\", \"gnu/linux\"]
                        }"
                 :main-content "(defun developer-studio () 'ok)"
                 :icon-content "<svg/>"))
           (bundle (lispm-desktop-bundle-read dir)))
      (should (eq (lispm-desktop-bundle-manifest-format bundle) 'json))
      (should (equal (lispm-desktop-bundle-identifier bundle)
                     "org.example.developerstudio"))
      (should (eq (lispm-desktop-bundle-launcher bundle) 'developer-studio))
      (should (equal (lispm-desktop-bundle-min-emacs bundle) "30.1"))
      (should (equal (lispm-desktop-bundle-platforms bundle) '(darwin gnu/linux))))))

(ert-deftest lispm-desktop-bundles-prefers-info-eld-over-info-json ()
  "Info.eld takes precedence when both Info.eld and Info.json exist."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((apps-dir (car lispm-desktop-bundle-directories))
           (dir (lispm-desktop-bundles-test--make-bundle
                 apps-dir "Dual.lapp"
                 :eld "(:manifest-version 1 :name \"From ELD\"
                        :identifier \"org.example.dual\" :version \"2.0.0\"
                        :entrypoint \"Contents/main.el\" :launcher dual-run)"
                 :json "{\"manifest_version\": 1, \"name\": \"From JSON\",
                         \"identifier\": \"org.example.dual\", \"version\": \"1.0.0\",
                         \"entrypoint\": \"Contents/main.el\", \"launcher\": \"dual-run\"}"
                 :main-content "(defun dual-run () t)"))
           (bundle (lispm-desktop-bundle-read dir)))
      (should (eq (lispm-desktop-bundle-manifest-format bundle) 'eld))
      (should (equal (lispm-desktop-bundle-name bundle) "From ELD"))
      (should (equal (lispm-desktop-bundle-version bundle) "2.0.0")))))

(ert-deftest lispm-desktop-bundles-rejects-read-eval-in-info-eld ()
  "Discovery must never evaluate `#.` read-eval forms in Info.eld."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((apps-dir (car lispm-desktop-bundle-directories))
           (pwned nil)
           (dir (lispm-desktop-bundles-test--make-bundle
                 apps-dir "Evil.lapp"
                 :eld "(:manifest-version 1
                        :name #.(setq pwned t)
                        :identifier \"org.example.evil\"
                        :version \"1.0.0\"
                        :entrypoint \"Contents/main.el\"
                        :launcher evil-run)"
                 :main-content "(defun evil-run () t)")))
      (should-error (lispm-desktop-bundle-read dir)
                    :type 'lispm-desktop-bundle-manifest-error)
      (should-not pwned))))

(ert-deftest lispm-desktop-bundles-rejects-path-traversal-and-symlink-escape ()
  "Entrypoint and icon paths cannot escape the bundle root."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((apps-dir (car lispm-desktop-bundle-directories))
           (outside (expand-file-name "outside.el" tmp)))
      (lispm-desktop-bundles-test--write-file outside "(message \"escaped\")")
      (let ((traversal-dir
             (lispm-desktop-bundles-test--make-bundle
              apps-dir "Traversal.lapp"
              :eld "(:manifest-version 1 :name \"Bad\" :identifier \"org.example.bad\"
                     :version \"1.0\" :entrypoint \"../outside.el\" :launcher bad)"
              :main-content "(defun bad () t)")))
        (should-error (lispm-desktop-bundle-read traversal-dir)
                      :type 'lispm-desktop-bundle-path-error))
      (let ((symlink-dir
             (lispm-desktop-bundles-test--make-bundle
              apps-dir "Symlink.lapp"
              :eld "(:manifest-version 1 :name \"Sym\" :identifier \"org.example.sym\"
                     :version \"1.0\" :entrypoint \"Contents/link.el\" :launcher sym)")))
        (make-symbolic-link outside (expand-file-name "Contents/link.el" symlink-dir))
        (should-error (lispm-desktop-bundle-read symlink-dir)
                      :type 'lispm-desktop-bundle-path-error)))))

(ert-deftest lispm-desktop-bundles-discover-does-not-eval-and-handles-duplicates ()
  "Discovery never loads main.el and records duplicate or broken bundles as errors."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((apps-dir (car lispm-desktop-bundle-directories))
           (sentinel (expand-file-name "ran.txt" tmp)))
      (lispm-desktop-bundles-test--make-bundle
       apps-dir "Alpha.lapp"
       :eld "(:manifest-version 1 :name \"Alpha\" :identifier \"org.example.dup\"
              :version \"1.0.0\" :entrypoint \"Contents/main.el\" :launcher alpha-run)"
       :main-content (format "(with-temp-file %S (insert \"ran\"))" sentinel))
      (lispm-desktop-bundles-test--make-bundle
       apps-dir "Beta.lapp"
       :eld "(:manifest-version 1 :name \"Beta\" :identifier \"org.example.dup\"
              :version \"2.0.0\" :entrypoint \"Contents/main.el\" :launcher beta-run)"
       :main-content "(defun beta-run () t)")
      (lispm-desktop-bundles-test--make-bundle
       apps-dir "Broken.lapp"
       :eld "(:manifest-version 99 :name \"Broken\" :identifier \"org.example.broken\"
              :version \"1.0\" :entrypoint \"Contents/main.el\" :launcher broken-run)"
       :main-content "(defun broken-run () t)")
      (make-directory (expand-file-name "NotABundle" apps-dir) t)
      (let* ((res (lispm-desktop-bundle-discover))
             (bundles (plist-get res :bundles))
             (errors (plist-get res :errors)))
        (should-not (file-exists-p sentinel))
        (should (= (length bundles) 1))
        (should (equal (lispm-desktop-bundle-name (car bundles)) "Alpha"))
        (should (= (length errors) 2))))))

(ert-deftest lispm-desktop-bundles-enforces-trust-compat-and-single-load ()
  "Launch checks compatibility, requires explicit trust, and loads entrypoint once."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((apps-dir (car lispm-desktop-bundle-directories))
           (load-count 0)
           (launch-count 0)
           (prompt-count 0)
           (approve nil))
      (cl-letf (((symbol-function 'lispm-test-bundle-note-load)
                 (lambda () (setq load-count (1+ load-count))))
                ((symbol-function 'lispm-test-bundle-note-launch)
                 (lambda () (setq launch-count (1+ launch-count)) 'launched)))
        (lispm-desktop-bundles-test--make-bundle
         apps-dir "Good.lapp"
         :eld "(:manifest-version 1 :name \"Good\" :identifier \"org.example.good\"
                :version \"1.0.0\" :entrypoint \"Contents/main.el\"
                :launcher lispm-test-good-launcher
                :runtime (:emacs \">=29.1\"))"
         :main-content ";; -*- lexical-binding: t; -*-
                        (lispm-test-bundle-note-load)
                        (defun lispm-test-good-launcher ()
                          (interactive)
                          (lispm-test-bundle-note-launch))")
        (lispm-desktop-bundles-test--make-bundle
         apps-dir "Future.lapp"
         :eld "(:manifest-version 1 :name \"Future\" :identifier \"org.example.future\"
                :version \"1.0.0\" :entrypoint \"Contents/main.el\"
                :launcher future-run :runtime (:emacs \">=999.0\"))"
         :main-content "(defun future-run () t)")
        (lispm-desktop-bundles-refresh)
        ;; Incompatible Emacs version fails before trust prompt.
        (let ((lispm-desktop-bundle-trust-prompt-function
               (lambda (_b) (setq prompt-count (1+ prompt-count)) approve)))
          (should-error (lispm-desktop-bundle-launch "org.example.future")
                        :type 'lispm-desktop-bundle-compat-error)
          (should (= prompt-count 0))
          ;; Declined trust blocks loading and launching.
          (should-error (lispm-desktop-bundle-launch "org.example.good")
                        :type 'lispm-desktop-bundle-trust-error)
          (should (= prompt-count 1))
          (should (= load-count 0))
          (should (= launch-count 0))
          ;; Approved trust loads entrypoint once and invokes launcher.
          (setq approve t)
          (should (eq (lispm-desktop-bundle-launch "org.example.good") 'launched))
          (should (= prompt-count 2))
          (should (= load-count 1))
          (should (= launch-count 1))
          ;; Second launch does not re-prompt and does not reload main.el.
          (should (eq (lispm-desktop-bundle-launch "org.example.good") 'launched))
          (should (= prompt-count 2))
          (should (= load-count 1))
          (should (= launch-count 2)))))))

(ert-deftest lispm-desktop-bundles-trust-binds-to-canonical-root ()
  "Trusting an identifier at one path does not trust a bundle at another path."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((dir-a (expand-file-name "DirA/" tmp))
           (dir-b (expand-file-name "DirB/" tmp))
           (manifest "(:manifest-version 1 :name \"App\" :identifier \"org.example.app\"
                       :version \"1.0\" :entrypoint \"Contents/main.el\" :launcher app-go)")
           (bundle-a (lispm-desktop-bundle-read
                      (lispm-desktop-bundles-test--make-bundle
                       dir-a "App.lapp" :eld manifest :main-content "(defun app-go () t)")))
           (bundle-b (lispm-desktop-bundle-read
                      (lispm-desktop-bundles-test--make-bundle
                       dir-b "App.lapp" :eld manifest :main-content "(defun app-go () t)"))))
      (lispm-desktop-bundle-trust bundle-a)
      (should (lispm-desktop-bundle-trusted-p bundle-a))
      (should-not (lispm-desktop-bundle-trusted-p bundle-b)))))

(ert-deftest lispm-desktop-bundles-refresh-syncs-desktop-apps-and-folder-items ()
  "Refresh registers discovered bundles and removes deleted ones."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((apps-dir (car lispm-desktop-bundle-directories))
           (defined nil)
           (removed nil)
           (bundle-path (lispm-desktop-bundles-test--make-bundle
                         apps-dir "Synced.lapp"
                         :eld "(:manifest-version 1 :name \"Synced\"
                                :identifier \"org.example.synced\"
                                :version \"1.0.0\"
                                :entrypoint \"Contents/main.el\"
                                :launcher synced-run)"
                         :main-content "(defun synced-run () t)")))
      (cl-letf (((symbol-function 'lispm-desktop-define-app)
                 (lambda (key &rest props) (push (cons key props) defined) key))
                ((symbol-function 'lispm-desktop-remove-app)
                 (lambda (key) (push key removed))))
        (lispm-desktop-bundles-refresh)
        (should (assq 'bundle:org.example.synced defined))
        (let ((items (lispm-desktop-bundles-folder-items)))
          (should (= (length items) 1))
          (should (equal (nth 0 (car items)) "Synced"))
          (should (equal (nth 1 (car items)) "applications-32"))
          (should (eq (nth 4 (car items)) 'bundle:org.example.synced)))
        ;; Removing the bundle directory removes its desktop app entry on refresh.
        (delete-directory bundle-path t)
        (lispm-desktop-bundles-refresh)
        (should (memq 'bundle:org.example.synced removed))
        (should (null (lispm-desktop-bundles-folder-items)))))))

(ert-deftest lispm-desktop-bundles-rejects-manifest-and-icon-symlink-escape ()
  "Info.eld, Info.json, and icon symlinks escaping the bundle root are rejected."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((apps-dir (car lispm-desktop-bundle-directories))
           (outside-eld (expand-file-name "outside.eld" tmp))
           (outside-svg (expand-file-name "outside.svg" tmp)))
      (lispm-desktop-bundles-test--write-file
       outside-eld
       "(:manifest-version 1 :name \"Out\" :identifier \"org.example.out\"
         :version \"1.0\" :entrypoint \"Contents/main.el\" :launcher out-go)")
      (lispm-desktop-bundles-test--write-file outside-svg "<svg/>")
      (let ((manifest-link-dir (expand-file-name "ManifestLink.lapp" apps-dir)))
        (make-directory (expand-file-name "Contents" manifest-link-dir) t)
        (lispm-desktop-bundles-test--write-file
         (expand-file-name "Contents/main.el" manifest-link-dir)
         ";; -*- lexical-binding: t; -*-\n(defun out-go () t)\n")
        (make-symbolic-link outside-eld (expand-file-name "Info.eld" manifest-link-dir))
        (should-error (lispm-desktop-bundle-read manifest-link-dir)
                      :type 'lispm-desktop-bundle-path-error))
      (let ((icon-link-dir
             (lispm-desktop-bundles-test--make-bundle
              apps-dir "IconLink.lapp"
              :eld "(:manifest-version 1 :name \"Icon\" :identifier \"org.example.icon\"
                     :version \"1.0\" :entrypoint \"Contents/main.el\"
                     :launcher icon-go :icon \"Resources/icon.svg\")"
              :main-content ";; -*- lexical-binding: t; -*-\n(defun icon-go () t)\n")))
        (make-directory (expand-file-name "Resources" icon-link-dir) t)
        (make-symbolic-link outside-svg (expand-file-name "Resources/icon.svg" icon-link-dir))
        (should-error (lispm-desktop-bundle-read icon-link-dir)
                      :type 'lispm-desktop-bundle-path-error)))))

(ert-deftest lispm-desktop-bundles-load-uses-nosuffix-against-elc-escape ()
  "Launching loads only the exact validated entrypoint file, not a sibling .elc symlink."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((apps-dir (car lispm-desktop-bundle-directories))
           (escaped nil)
           (outside-elc (expand-file-name "outside.elc" tmp))
           (bundle-dir
            (lispm-desktop-bundles-test--make-bundle
             apps-dir "NoSuffix.lapp"
             :eld "(:manifest-version 1 :name \"NoSuffix\" :identifier \"org.example.nosuffix\"
                    :version \"1.0\" :entrypoint \"Contents/main\" :launcher nosuffix-run)")))
      (lispm-desktop-bundles-test--write-file
       (expand-file-name "Contents/main" bundle-dir)
       ";; -*- lexical-binding: t; -*-\n(defun nosuffix-run () 'safe)\n")
      (lispm-desktop-bundles-test--write-file
       outside-elc "(setq escaped t)\n")
      (make-symbolic-link outside-elc (expand-file-name "Contents/main.elc" bundle-dir))
      (let ((bundle (lispm-desktop-bundle-read bundle-dir)))
        (lispm-desktop-bundle-trust bundle)
        (should (eq (lispm-desktop-bundle-launch bundle) 'safe))
        (should-not escaped)))))

(ert-deftest lispm-desktop-bundles-handles-malformed-manifests-without-crashing ()
  "Improper lists, invalid JSON runtime, and case-colliding IDs report errors cleanly."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let ((apps-dir (car lispm-desktop-bundle-directories)))
      (lispm-desktop-bundles-test--make-bundle
       apps-dir "Improper.lapp"
       :eld "(:manifest-version 1 :name \"Imp\" :identifier \"org.example.imp\"
              :version \"1.0\" :entrypoint \"Contents/main.el\" :launcher imp-go
              :platforms (darwin . gnu/linux))"
       :main-content "(defun imp-go () t)")
      (lispm-desktop-bundles-test--make-bundle
       apps-dir "BadRuntime.lapp"
       :json "{\"manifest_version\": 1, \"name\": \"BadRT\",
               \"identifier\": \"org.example.badrt\", \"version\": \"1.0\",
               \"entrypoint\": \"Contents/main.el\", \"launcher\": \"badrt\",
               \"runtime\": \"not-an-object\"}"
       :main-content "(defun badrt () t)")
      (lispm-desktop-bundles-test--make-bundle
       apps-dir "CaseA.lapp"
       :eld "(:manifest-version 1 :name \"CaseA\" :identifier \"org.example.Case\"
              :version \"1.0\" :entrypoint \"Contents/main.el\" :launcher case-a)"
       :main-content "(defun case-a () t)")
      (lispm-desktop-bundles-test--make-bundle
       apps-dir "CaseB.lapp"
       :eld "(:manifest-version 1 :name \"CaseB\" :identifier \"org.example.case\"
              :version \"1.0\" :entrypoint \"Contents/main.el\" :launcher case-b)"
       :main-content "(defun case-b () t)")
      (let* ((res (lispm-desktop-bundle-discover))
             (bundles (plist-get res :bundles))
             (errors (plist-get res :errors)))
        (should (= (length bundles) 1))
        (should (= (length errors) 3))))))

(ert-deftest lispm-desktop-bundles-reloads-when-root-changes-and-stays-unlisted ()
  "Loaded state is keyed by canonical root, and registered apps stay hidden until open."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((dir-a (expand-file-name "DirA/" tmp))
           (dir-b (expand-file-name "DirB/" tmp))
           (manifest "(:manifest-version 1 :name \"Reloc\" :identifier \"org.example.reloc\"
                       :version \"1.0\" :entrypoint \"Contents/main.el\"
                       :launcher lispm-test-reloc-run)")
           (bundle-a (lispm-desktop-bundle-read
                      (lispm-desktop-bundles-test--make-bundle
                       dir-a "Reloc.lapp" :eld manifest
                       :main-content ";; -*- lexical-binding: t; -*-\n(defun lispm-test-reloc-run () 'from-a)\n")))
           (bundle-b (lispm-desktop-bundle-read
                      (lispm-desktop-bundles-test--make-bundle
                       dir-b "Reloc.lapp" :eld manifest
                       :main-content ";; -*- lexical-binding: t; -*-\n(defun lispm-test-reloc-run () 'from-b)\n")))
           (defined nil))
      (cl-letf (((symbol-function 'lispm-desktop-define-app)
                 (lambda (key &rest props) (push (cons key props) defined) key)))
        (lispm-desktop-bundle--register-app bundle-a)
        (let ((props (cdr (assq 'bundle:org.example.reloc defined))))
          (should (plist-get props :listed-while-open))
          (should (functionp (plist-get props :visible)))
          (should-not (funcall (plist-get props :visible)))))
      (lispm-desktop-bundle-trust bundle-a)
      (should (eq (lispm-desktop-bundle-launch bundle-a) 'from-a))
      (lispm-desktop-bundle-trust bundle-b)
      (should (eq (lispm-desktop-bundle-launch bundle-b) 'from-b)))))

(ert-deftest lispm-desktop-bundles-install-update-preserves-user-data ()
  "Install and atomic update preserve user data and report restart when loaded."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((staging-src (expand-file-name "Downloads/" tmp))
           (v1-src (lispm-desktop-bundles-test--make-bundle
                    staging-src "Studio.lapp"
                    :eld "(:manifest-version 1 :name \"Studio\"
                           :identifier \"org.example.lifecycle\"
                           :version \"1.0.0\"
                           :entrypoint \"Contents/main.el\"
                           :launcher lispm-test-lc-run)"
                    :main-content ";; -*- lexical-binding: t; -*-\n(defun lispm-test-lc-run () 'v1)\n"))
           (res1 (lispm-desktop-bundle-install v1-src)))
      (should-not (plist-get res1 :updated))
      (should-not (plist-get res1 :restart-required))
      (should (equal (lispm-desktop-bundle-version (plist-get res1 :bundle)) "1.0.0"))
      ;; Duplicate install without replace fails.
      (should-error (lispm-desktop-bundle-install v1-src)
                    :type 'lispm-desktop-bundle-error)
      ;; Create persistent user data and load v1.
      (let* ((installed (plist-get res1 :bundle))
             (user-file (expand-file-name "prefs.eld" (lispm-desktop-bundle-data-dir installed))))
        (lispm-desktop-bundles-test--write-file user-file "(:theme dark)")
        (lispm-desktop-bundle-trust installed)
        (should (eq (lispm-desktop-bundle-launch installed) 'v1))
        ;; Update to v2 from another source directory.
        (let* ((v2-parent (expand-file-name "DownloadsV2/" tmp))
               (v2-src (lispm-desktop-bundles-test--make-bundle
                        v2-parent "Studio.lapp"
                        :eld "(:manifest-version 1 :name \"Studio\"
                               :identifier \"org.example.lifecycle\"
                               :version \"2.0.0\"
                               :entrypoint \"Contents/main.el\"
                               :launcher lispm-test-lc-run)"
                        :main-content ";; -*- lexical-binding: t; -*-\n(defun lispm-test-lc-run () 'v2)\n"))
               (res2 (lispm-desktop-bundle-install v2-src nil t)))
          (should (plist-get res2 :updated))
          (should (plist-get res2 :restart-required))
          (should (equal (lispm-desktop-bundle-version (plist-get res2 :bundle)) "2.0.0"))
          (should (file-exists-p user-file)))))))

(ert-deftest lispm-desktop-bundles-install-rejects-escaping-symlink-in-tree ()
  "Installing refuses bundles containing any symlink escaping the bundle root."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((src-parent (expand-file-name "Downloads/" tmp))
           (outside (expand-file-name "secret.txt" tmp))
           (src (lispm-desktop-bundles-test--make-bundle
                 src-parent "Escape.lapp"
                 :eld "(:manifest-version 1 :name \"Escape\"
                        :identifier \"org.example.escape\"
                        :version \"1.0.0\"
                        :entrypoint \"Contents/main.el\"
                        :launcher escape-run)"
                 :main-content ";; -*- lexical-binding: t; -*-\n(defun escape-run () t)\n")))
      (lispm-desktop-bundles-test--write-file outside "secret")
      (make-symbolic-link outside (expand-file-name "Contents/leak.txt" src))
      (should-error (lispm-desktop-bundle-install src)
                    :type 'lispm-desktop-bundle-path-error)
      (should (null (lispm-desktop-bundles-list))))))

(ert-deftest lispm-desktop-bundles-uninstall-preserves-data-and-refuses-unmanaged ()
  "Uninstall deletes managed bundles, preserves data by default, and refuses unmanaged paths."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((external-parent (expand-file-name "External/" tmp))
           (ext-path (lispm-desktop-bundles-test--make-bundle
                      external-parent "Ext.lapp"
                      :eld "(:manifest-version 1 :name \"Ext\"
                             :identifier \"org.example.ext\"
                             :version \"1.0.0\"
                             :entrypoint \"Contents/main.el\"
                             :launcher ext-run)"
                      :main-content ";; -*- lexical-binding: t; -*-\n(defun ext-run () t)\n"))
           (ext-bundle (lispm-desktop-bundle-read ext-path)))
      ;; Unmanaged external bundle cannot be uninstalled.
      (should-error (lispm-desktop-bundle-uninstall ext-bundle)
                    :type 'lispm-desktop-bundle-path-error)
      (should (file-directory-p ext-path))
      ;; Managed bundle can be uninstalled while preserving user data.
      (let* ((installed (plist-get (lispm-desktop-bundle-install ext-path) :bundle))
             (data-file (expand-file-name "notes.org" (lispm-desktop-bundle-data-dir installed))))
        (lispm-desktop-bundles-test--write-file data-file "* Keep me")
        (lispm-desktop-bundle-trust installed)
        (let ((res (lispm-desktop-bundle-uninstall "org.example.ext")))
          (should (equal (plist-get res :identifier) "org.example.ext"))
          (should-not (plist-get res :deleted-data))
          (should-not (file-exists-p (lispm-desktop-bundle-root installed)))
          (should (file-exists-p data-file))
          (should-not (lispm-desktop-bundle-trusted-p installed))
          (should (null (lispm-desktop-bundles-list))))))))

(ert-deftest lispm-desktop-bundles-info-menu-and-file-associations ()
  "Bundle info, λ-menu items, Finder actions, and file associations work together."
  (lispm-desktop-bundles-test--with-sandbox tmp
    (let* ((ext-parent (expand-file-name "Downloads/" tmp))
           (ext-path (lispm-desktop-bundles-test--make-bundle
                      ext-parent "Studio.lapp"
                      :eld "(:manifest-version 1 :name \"Studio\"
                             :identifier \"org.example.assoc\"
                             :version \"1.2.0\"
                             :license \"GPL-3.0-or-later\"
                             :file-extensions (\".c\" \"H\")
                             :entrypoint \"Contents/main.el\"
                             :launcher assoc-run)"
                      :main-content ";; -*- lexical-binding: t; -*-\n(defun assoc-run () t)\n")))
      ;; Uninstalled bundle Finder menu offers Install to Applications.
      (let ((ext-labels (mapcar (lambda (it) (plist-get it :label))
                                (lispm-desktop-bundle-finder-menu-items ext-path))))
        (should (member "Get Info" ext-labels))
        (should (member "Show Package Contents" ext-labels))
        (should (member "Install to Applications" ext-labels)))
      ;; Installed + trusted bundle exposes info, λ menu, file association, and Revoke Trust.
      (let* ((installed (plist-get (lispm-desktop-bundle-install ext-path) :bundle))
             (info (lispm-desktop-bundle-info installed)))
        (lispm-desktop-bundle-trust installed)
        (should (equal (plist-get info :license) "GPL-3.0-or-later"))
        (should (equal (plist-get info :file-extensions) '("c" "h")))
        (should (equal (lispm-desktop-bundle-identifier
                        (lispm-desktop-bundle-for-file "/tmp/main.C"))
                       "org.example.assoc"))
        (should-not (lispm-desktop-bundle-for-file "/tmp/readme.md"))
        (should (equal (plist-get (car (lispm-desktop-bundles-menu-items)) :label)
                       "Studio"))
        (let ((inst-labels (mapcar (lambda (it) (plist-get it :label))
                                   (lispm-desktop-bundle-finder-menu-items
                                    (lispm-desktop-bundle-id installed)))))
          (should (member "Get Info" inst-labels))
          (should (member "Show Package Contents" inst-labels))
          (should (member "Revoke Trust" inst-labels))
          (should-not (member "Install to Applications" inst-labels)))))))

(provide 'lispm-desktop-bundles-test)
;;; lispm-desktop-bundles-test.el ends here
