;;; lispm-character-rag.el --- Hybrid RAG knowledge base for characters  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Character RAG capability extension: per-character knowledge directories,
;; lorebook entries, prompt/context hooks, `rag_search' and `knowledge_add'
;; tools, and character form fields — delegating tokenization, chunking,
;; BM25, cosine similarity, and cache I/O to Layer-2 `lispm-index' (#220).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'lispm-i18n)
(require 'lispm-exec)
(require 'lispm-core)
(require 'lispm-api)
(require 'lispm-tools)
(require 'lispm-index)
(require 'lispm-memory)
(require 'lispm-characters)

;;;; Character extension slots & predicate

(defun lispm-character-rag (character)
  "Non-nil when RAG knowledge retrieval is enabled for CHARACTER."
  (lispm-character-extension character :rag))

(gv-define-setter lispm-character-rag (value character)
  `(setf (lispm-character-extension ,character :rag) ,value))

(defun lispm-character-knowledge (character)
  "Extra RAG knowledge paths configured on CHARACTER."
  (lispm-character-extension character :knowledge))

(gv-define-setter lispm-character-knowledge (value character)
  `(setf (lispm-character-extension ,character :knowledge) ,value))

(defun lispm-character-embedding-model (character)
  "Embedding model configured for CHARACTER's RAG vector retrieval."
  (lispm-character-extension character :embedding-model))

(gv-define-setter lispm-character-embedding-model (value character)
  `(setf (lispm-character-extension ,character :embedding-model) ,value))

(defun lispm-character-rag-enabled-p (character-or-agent)
  "Non-nil when CHARACTER-OR-AGENT has its RAG knowledge base enabled."
  (when-let* ((character (cond ((lispm-principal-p character-or-agent)
                                (lispm-agent-character* character-or-agent))
                               ((lispm-character-p character-or-agent)
                                character-or-agent)
                               (t (lispm-get-character character-or-agent t)))))
    (and (or (lispm-character-rag character)
             (lispm-character-knowledge character)
             (lispm-character-embedding-model character)
             (lispm-character-knowledge-files character))
         t)))

;;;; Hybrid RAG knowledge base backed by `lispm-index'

(defcustom lispm-character-rag-top-k 4
  "How many knowledge chunks a character's conversation injects by default."
  :type 'integer
  :group 'lispm)

(defcustom lispm-character-rag-chunk-size 1000
  "Maximum characters per knowledge chunk before splitting by paragraphs."
  :type 'integer
  :group 'lispm)

(defcustom lispm-character-rag-timeout 5
  "Timeout in seconds for character embedding HTTP requests."
  :type 'integer
  :group 'lispm-characters)

(defvaralias 'lispm-characters--rag-query-cache 'lispm-index-query-cache)

(defvar lispm-characters--rag-warming (make-hash-table :test #'equal)
  "Active background RAG embedding warmups, keyed by `(NAME MODEL URL QUERY)'.")

(defun lispm-character-knowledge-directory (character)
  "The `knowledge/' directory of CHARACTER, where its lorebook and docs live."
  (let ((name (lispm-character-name (lispm-get-character character))))
    (expand-file-name "knowledge/" (lispm-character-directory name))))

(defun lispm-characters--knowledge-paths (character)
  "Extra knowledge paths configured on CHARACTER via `#+knowledge:'."
  (let* ((ch (lispm-get-character character))
         (raw (lispm-character-knowledge ch))
         (base (file-name-directory
                (or (lispm-character-file ch)
                    (expand-file-name "character.org"
                                      (lispm-character-directory
                                       (lispm-character-name ch)))))))
    (cond ((null raw) nil)
          ((listp raw) (mapcar (lambda (p) (expand-file-name p base)) raw))
          ((stringp raw)
           (mapcar (lambda (part) (expand-file-name (string-trim part) base))
                   (split-string raw "," t "[ \t\n]+"))))))

(defun lispm-character-knowledge-files (character)
  "All readable `.org', `.md' and `.txt' knowledge files of CHARACTER."
  (let* ((character (lispm-get-character character))
         (dir (lispm-character-knowledge-directory character))
         (sources (append (and (file-directory-p dir) (list dir))
                          (lispm-characters--knowledge-paths character)))
         files)
    (dolist (source sources)
      (cond ((and (file-regular-p source) (file-readable-p source))
             (push (expand-file-name source) files))
            ((file-directory-p source)
             (dolist (file (directory-files-recursively
                            source "\\.\\(?:org\\|md\\|txt\\)\\'" nil))
               (when (and (file-regular-p file) (file-readable-p file)
                          (not (string-prefix-p "."
                                                (file-name-nondirectory file))))
                 (push (expand-file-name file) files))))))
    (delete-dups (nreverse files))))

(defun lispm-character-rag-chunks (character)
  "All RAG chunks across CHARACTER's knowledge files."
  (seq-mapcat
   (lambda (file)
     (lispm-index-file-chunks file lispm-character-rag-chunk-size 'knowledge))
   (lispm-character-knowledge-files character)))

(defun lispm-characters--character-backend (character)
  "Backend plist for CHARACTER, falling back to the active LispM backend."
  (let ((character (lispm-get-character character)))
    (or (lispm-character-endpoint character)
        (and (lispm-character-backend character)
             (lispm-backend (lispm-character-backend character)))
        (when-let* ((name (lispm-backend-name)))
          (lispm-backend name)))))

(defun lispm-characters--fetch-embeddings (backend model texts)
  "Fetch embeddings from BACKEND for MODEL and TEXTS via `lispm-index'."
  (lispm-index-fetch-embeddings backend model texts lispm-character-rag-timeout))

(defun lispm-characters--fetch-embeddings-async (backend model texts callback)
  "Fetch embeddings asynchronously from BACKEND for MODEL and TEXTS."
  (lispm-index-fetch-embeddings-async
   backend model texts callback lispm-character-rag-timeout))

(defun lispm-characters--rag-index-file (character)
  "File caching embedding vectors for CHARACTER."
  (expand-file-name ".rag-index.eld"
                    (lispm-character-directory
                     (lispm-character-name (lispm-get-character character)))))

(defalias 'lispm-characters--rag-read-cache #'lispm-index-read-cache)
(defalias 'lispm-characters--rag-write-cache #'lispm-index-write-cache)

(defun lispm-characters--rag-embedding-scores (character query chunks)
  "Return `(CHUNK-ID . COSINE-SCORE)' synchronously for CHARACTER, or nil."
  (let* ((character (lispm-get-character character))
         (model (or (lispm-character-embedding-model character)
                    lispm-embedding-model))
         (backend (and model (lispm-characters--character-backend character))))
    (lispm-index-embedding-scores
     (lispm-characters--rag-index-file character) backend model query chunks)))

(defun lispm-characters--warm-embeddings-async (character query chunks
                                                          &optional callback)
  "Fetch missing embeddings for CHARACTER, QUERY and CHUNKS without blocking."
  (let* ((character (lispm-get-character character))
         (model (or (lispm-character-embedding-model character)
                    lispm-embedding-model))
         (backend (and model (lispm-characters--character-backend character))))
    (if (not (and model backend chunks))
        (when callback (funcall callback nil))
      (let* ((index-file (lispm-characters--rag-index-file character))
             (cache (lispm-index-read-cache index-file))
             (missing (seq-filter
                       (lambda (c)
                         (not (gethash (concat model ":" (plist-get c :id)) cache)))
                       chunks))
             (q-vec (gethash (lispm-index-query-key backend model query)
                             lispm-index-query-cache)))
        (if (and (null missing) q-vec)
            (when callback
              (funcall callback
                       (lispm-index-scores-from-cache model chunks cache q-vec)))
          (let ((warm-key (list (lispm-character-name character)
                                model (plist-get backend :url) query)))
            (if-let* ((existing (gethash warm-key lispm-characters--rag-warming)))
                (when callback
                  (puthash warm-key (cons callback existing)
                           lispm-characters--rag-warming))
              (puthash warm-key (list (or callback #'ignore))
                       lispm-characters--rag-warming)
              (let ((texts (append (mapcar (lambda (c)
                                             (concat (plist-get c :title) "\n"
                                                     (plist-get c :text)))
                                           missing)
                                   (unless q-vec (list query))))
                    (handed-off nil))
                (unwind-protect
                    (progn
                      (lispm-characters--fetch-embeddings-async
                       backend model texts
                       (lambda (vecs)
                         (let ((callbacks (nreverse
                                           (gethash warm-key
                                                    lispm-characters--rag-warming)))
                               (resolved-q-vec q-vec)
                               (active-cache cache))
                           (remhash warm-key lispm-characters--rag-warming)
                           (when vecs
                             (let ((dirty nil)
                                   (merged (lispm-index-read-cache index-file)))
                               (cl-loop for c in missing
                                        for v in vecs
                                        when v
                                        do (puthash (concat model ":"
                                                            (plist-get c :id))
                                                    v merged)
                                           (setq dirty t))
                               (when dirty
                                 (lispm-index-write-cache index-file merged)
                                 (setq active-cache merged))
                               (unless resolved-q-vec
                                 (setq resolved-q-vec (nth (length missing) vecs))
                                 (lispm-index-cache-query-vec
                                  backend model query resolved-q-vec))))
                           (let ((scores (and resolved-q-vec
                                              (lispm-index-scores-from-cache
                                               model chunks active-cache
                                               resolved-q-vec))))
                             (dolist (cb callbacks)
                               (unless (eq cb #'ignore)
                                 (funcall cb scores)))))))
                      (setq handed-off t))
                  (unless handed-off
                    (remhash warm-key lispm-characters--rag-warming)))))))))))

(defun lispm-characters--rag-embedding-scores-cached (character query chunks)
  "Return cached embedding scores for CHARACTER, QUERY and CHUNKS, warming async."
  (let* ((character (lispm-get-character character))
         (model (or (lispm-character-embedding-model character)
                    lispm-embedding-model))
         (backend (and model (lispm-characters--character-backend character))))
    (when (and model backend chunks)
      (let* ((cache (lispm-index-read-cache
                     (lispm-characters--rag-index-file character)))
             (missing (seq-filter
                       (lambda (c)
                         (not (gethash (concat model ":" (plist-get c :id)) cache)))
                       chunks))
             (q-vec (gethash (lispm-index-query-key backend model query)
                             lispm-index-query-cache)))
        (when (or missing (not q-vec))
          (lispm-characters--warm-embeddings-async character query chunks))
        (and q-vec
             (lispm-index-scores-from-cache model chunks cache q-vec))))))

(defun lispm-character-rag-search (character query &optional limit)
  "Search CHARACTER's knowledge base for QUERY using hybrid RAG.
Return at most LIMIT (default `lispm-character-rag-top-k') matching
chunk plists, each with `:score'."
  (let* ((character (lispm-get-character character))
         (chunks (lispm-character-rag-chunks character))
         (limit (or limit lispm-character-rag-top-k)))
    (when chunks
      (lispm-index-rank
       chunks
       (lispm-index-bm25-scores query chunks)
       (lispm-characters--rag-embedding-scores character query chunks)
       limit))))

(defun lispm-characters--default-embedder-p ()
  "Return non-nil when `lispm-embedding-function' uses the built-in curl fetcher."
  (memq lispm-embedding-function
        (list #'lispm-index-fetch-embeddings
              #'lispm-characters--fetch-embeddings)))

(defun lispm-character-rag-search-async (character query limit callback)
  "Search CHARACTER's knowledge base for QUERY without blocking.
Call CALLBACK with at most LIMIT matching chunk plists."
  (let* ((character (lispm-get-character character))
         (chunks (lispm-character-rag-chunks character))
         (limit (or limit lispm-character-rag-top-k)))
    (cond
     ((null chunks)
      (funcall callback nil))
     ((not (lispm-characters--default-embedder-p))
      (let* ((bm25 (lispm-index-bm25-scores query chunks))
             (emb (lispm-characters--rag-embedding-scores character query chunks)))
        (funcall callback (lispm-index-rank chunks bm25 emb limit))))
     (t
      (let ((bm25 (lispm-index-bm25-scores query chunks))
            (model (or (lispm-character-embedding-model character)
                       lispm-embedding-model))
            (backend (lispm-characters--character-backend character)))
        (if (not (and model backend))
            (funcall callback (lispm-index-rank chunks bm25 nil limit))
          (lispm-characters--warm-embeddings-async
           character query chunks
           (lambda (emb)
             (funcall callback
                      (lispm-index-rank chunks bm25 emb limit))))))))))

(defun lispm-character-rag-add (character title content &optional keywords)
  "Add or update a lorebook entry TITLE with CONTENT and KEYWORDS
in CHARACTER's knowledge base."
  (let* ((character (lispm-get-character character))
         (dir (lispm-character-knowledge-directory character))
         (file (expand-file-name "lorebook.org" dir))
         (tags (and keywords
                    (if (listp keywords)
                        keywords
                      (split-string keywords "[, \t:]+" t))))
         (tag-str (if tags (concat "  :" (string-join tags ":") ":") ""))
         (clean-title (lispm-oneline title 120)))
    (make-directory dir t)
    (let ((buffer (lispm-memory-visit
                   file
                   (format "#+title: Knowledge of %s\n"
                           (lispm-character-title* character))
                   t)))
      (with-current-buffer buffer
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (point-min))
            (let ((re (concat "^\\*+ +\\(?:" (regexp-quote clean-title)
                              "\\)\\(?:[ \t]+:.*:\\)?[ \t]*$")))
              (if (re-search-forward re nil t)
                  (let ((beg (line-beginning-position))
                        (end (if (re-search-forward "^\\*+ " nil t)
                                 (line-beginning-position)
                               (point-max))))
                    (delete-region beg end)
                    (goto-char beg))
                (goto-char (point-max))
                (unless (bolp) (insert "\n"))))
            (insert "* " clean-title tag-str "\n"
                    (org-escape-code-in-string (string-trim content)) "\n")))
        (lispm-memory-save buffer)))
    (lispm-git-commit (symbol-name (lispm-character-name character))
                      (format "%s: knowledge: %s"
                              (lispm-character-name character) clean-title))
    file))

(defun lispm-characters--rag-format (chunks)
  "Format RAG CHUNKS for display in a prompt or tool result."
  (mapconcat (lambda (c)
               (format "[%s · %s]\n%s"
                       (file-name-nondirectory (plist-get c :file))
                       (plist-get c :title)
                       (plist-get c :text)))
             chunks "\n\n"))

(defun lispm-characters--rag-prompt (agent)
  "System prompt section summarizing a character's RAG knowledge base for AGENT."
  (when-let* ((character (lispm-agent-character* agent))
              ((lispm-character-rag-enabled-p character))
              (files (lispm-character-knowledge-files character)))
    (format "# Your knowledge base (RAG)\nSources (%d): %s. Use `rag_search' to query your knowledge base and `knowledge_add' to record new lorebook entries.\n"
            (length files)
            (mapconcat #'file-name-nondirectory (seq-take files 10) ", "))))

(defun lispm-characters--rag-context (agent)
  "Request context section retrieving RAG passages for AGENT's current turn."
  (when-let* ((character (lispm-agent-character* agent))
              ((lispm-character-rag-enabled-p character))
              ((lispm-character-knowledge-files character))
              (input (cdr (lispm-characters-last-input agent)))
              ((not (string-empty-p input)))
              (chunks (lispm-character-rag-chunks character)))
    (let* ((bm25 (lispm-index-bm25-scores input chunks))
           (emb (if (lispm-characters--default-embedder-p)
                    (lispm-characters--rag-embedding-scores-cached
                     character input chunks)
                  (lispm-characters--rag-embedding-scores character input chunks)))
           (hits (lispm-index-rank chunks bm25 emb lispm-character-rag-top-k)))
      (when hits
        (concat "Relevant passages from your knowledge base for this turn:\n"
                (lispm-truncate (lispm-characters--rag-format hits) 6000))))))

(add-hook 'lispm-system-prompt-functions #'lispm-characters--rag-prompt t)
(add-hook 'lispm-request-context-functions #'lispm-characters--rag-context t)

(lispm-deftool rag_search
    ((query string "Words, concepts or names to look up in your knowledge base.")
     (limit integer "Maximum passages to return, 4 by default." :optional t))
  "Search your knowledge base (RAG lorebook and attached documents) using
hybrid vector embeddings and BM25 keyword retrieval."
  :permission read
  :async t
  :concurrency 'parallel
  :for #'lispm-character-rag-enabled-p
  (let* ((character (or (lispm-agent-character* lispm-current-agent)
                        (error "You are no character")))
         (empty (not (lispm-character-knowledge-files character))))
    (lispm-character-rag-search-async
     character query (or limit lispm-character-rag-top-k)
     (lambda (hits)
       (funcall done
                (cond
                 (hits (lispm-characters--rag-format hits))
                 (empty "Your knowledge base is empty; add entries with knowledge_add or place files in your knowledge/ directory.")
                 (t "No matching passages found in your knowledge base.")))))
    nil))

(lispm-deftool knowledge_add
    ((title string "Heading of the knowledge or lorebook entry.")
     (content string "The knowledge content to store for RAG retrieval.")
     (keywords string "Comma-separated trigger keywords or tags for Lorebook matching." :optional t))
  "Add or update an entry in your personal RAG knowledge base (`knowledge/lorebook.org')."
  :permission memory
  :for #'lispm-character-rag-enabled-p
  (let ((character (or (lispm-agent-character* lispm-current-agent)
                       (error "You are no character"))))
    (lispm-character-rag-add character title content keywords)
    (format "Saved \"%s\" in your knowledge base." title)))

;;;; Extension registration

(lispm-character-register-extension
 'rag
 :keys '(:rag :knowledge :embedding-model)
 :read (lambda (line bool _symbol)
         (list :rag (funcall bool "rag")
               :knowledge (funcall line "knowledge")
               :embedding-model (funcall line "embedding-model")))
 :format (lambda (props line-fn)
           `(("rag" . ,(and (plist-get props :rag) "yes"))
             ("knowledge" . ,(funcall line-fn (plist-get props :knowledge)))
             ("embedding-model" . ,(funcall line-fn (plist-get props :embedding-model)))))
 :form-values (lambda (character)
                `((rag . ,(and character (lispm-character-rag-enabled-p character)))
                  (knowledge . ,(and character (lispm-character-knowledge character)))
                  (embedding-model . ,(and character (lispm-character-embedding-model character)))))
 :form-props (lambda (get)
               (let ((rag (and (funcall get 'rag) t)))
                 (list :rag rag
                       :knowledge (and rag (funcall get 'knowledge))
                       :embedding-model (and rag (funcall get 'embedding-model)))))
 :form-fields (lambda ()
                `((rag :type check :label ,(lispm-tr "Knowledge")
                       :text ,(lispm-tr "Use a knowledge base (RAG & Lorebook)"))
                  (knowledge :type text :label ,(lispm-tr "Knowledge files")
                             :help ,(lispm-tr "Files or folders of its knowledge base, separated by commas.")
                             :when ,(lispm-characters-when-checked 'rag))
                  (embedding-model :type text :label ,(lispm-tr "Embedding model")
                                   :help ,(lispm-tr "For /v1/embeddings vector search; empty for local BM25.")
                                   :when ,(lispm-characters-when-checked 'rag)))))

(provide 'lispm-character-rag)
;;; lispm-character-rag.el ends here
