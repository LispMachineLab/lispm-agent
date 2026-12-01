;;; lispm-index.el --- Shared Layer-2 hybrid BM25 and embedding retrieval engine  -*- lexical-binding: t; -*-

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

;; Canonical Layer-2 hybrid retrieval engine (#220) shared by `lispm-memory'
;; (multi-source `recall' over `memory.org', `episodes/*.org', and archived
;; session handover summaries) and `lispm-character-rag' (Layer 3).
;;
;; Model Basis Proof:
;;   Domain: Ranked lexical + vector retrieval over Org/Markdown/text chunks.
;;   Basis: (lispm-index-tokenize, lispm-index-file-chunks,
;;           lispm-index-bm25-scores, lispm-index-rank,
;;           lispm-index-embedding-scores).
;;   1. Minimality: Eliminates coupling redundancy between Layer-2 `recall'
;;      and Layer-3 `lispm-character-rag'; every operator covers an
;;      irreducible stage (tokenization, chunking, lexical BM25, vector
;;      cosine, score fusion).
;;   2. Tightness: Chunks are content-addressed plists cached incrementally by
;;      `(mtime, size)'; embeddings cache in `.rag-index.eld' via atomic write.
;;   3. Orthogonality: Pure retrieval algebra independent of character, role,
;;      or memory domain policy.
;;   4. Canonicity: Single BM25 + cosine implementation in the repository.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'lispm-exec)
(require 'lispm-core)
(require 'lispm-api)

;;;; Customization & shared caches

(defcustom lispm-embedding-model nil
  "Default embedding model name for `/v1/embeddings' vector search, or nil.
When nil, retrieval uses local BM25, identifier subtokens, and CJK bigrams."
  :type '(choice (const :tag "Local BM25 only" nil) string)
  :group 'lispm)

(defcustom lispm-index-chunk-size 1000
  "Default maximum characters per indexed chunk when splitting paragraphs."
  :type 'natnum
  :group 'lispm)

(defcustom lispm-index-embedding-timeout 5
  "Timeout in seconds for `/embeddings' HTTP requests."
  :type 'natnum
  :group 'lispm)

(defvar lispm-embedding-function #'lispm-index-fetch-embeddings
  "Function fetching embedding vectors for `(BACKEND MODEL TEXTS)'.
Returns a list of float vectors, one per string in TEXTS, or nil on failure.")

(defvar lispm-index-query-cache (make-hash-table :test #'equal)
  "In-memory cache mapping `(URL MODEL QUERY)' to float embedding vectors.")

(defvar lispm-index--file-cache (make-hash-table :test #'equal)
  "In-memory cache mapping `(FILE MAX-SIZE SOURCE)' to `(STAMP . CHUNKS)'.")

;;;; 1. Multilingual & identifier-aware tokenization

(defun lispm-index--split-camel (word)
  "Split camelCase/PascalCase ASCII WORD into lowercase subtokens."
  (let ((spaced (let ((case-fold-search nil))
                  (replace-regexp-in-string
                   "\\([a-z0-9]\\)\\([A-Z]\\)" "\\1 \\2" word))))
    (split-string (downcase spaced) "[^a-z0-9]+" t)))

(defun lispm-index-tokenize (text)
  "Tokenize TEXT into ASCII words, code identifier parts, and CJK n-grams."
  (let ((raw (or text ""))
        tokens)
    (save-match-data
      (let ((pos 0))
        (while (string-match
                (concat "[A-Za-z0-9_]+\\(?:-[A-Za-z0-9_]+\\)*"
                        "\\|[^][:ascii:] \t\n\r.,;:!?(){}\"'`~@#$%^&*+=<>|/\\[-]+")
                raw pos)
          (let ((seg (match-string 0 raw)))
            (setq pos (match-end 0))
            (if (string-match-p "\\`[[:ascii:]]+\\'" seg)
                (let ((low (downcase seg))
                      (parts (lispm-index--split-camel seg)))
                  (when (or (> (length low) 1)
                            (string-match-p "\\`[0-9]\\'" low))
                    (push low tokens))
                  (when (> (length parts) 1)
                    (dolist (p parts)
                      (when (> (length p) 1)
                        (push p tokens)))))
              (let* ((low (downcase seg))
                     (len (length low)))
                (dotimes (i len)
                  (push (substring low i (1+ i)) tokens)
                  (when (< (1+ i) len)
                    (push (substring low i (+ i 2)) tokens)))))))))
    (nreverse tokens)))

;;;; 2. Paragraph & Org/Markdown file chunking with stamp cache

(defun lispm-index-split-paragraphs (text &optional max-size)
  "Split TEXT into pieces of at most MAX-SIZE characters along paragraphs."
  (let ((max-size (or max-size lispm-index-chunk-size))
        (paras (split-string (string-trim (or text "")) "\n[ \t]*\n+" t))
        chunks current)
    (dolist (para paras)
      (setq para (string-trim para))
      (cond ((string-empty-p para) nil)
            ((null current) (setq current para))
            ((<= (+ (length current) 2 (length para)) max-size)
             (setq current (concat current "\n\n" para)))
            (t (push current chunks)
               (setq current para))))
    (when (and current (not (string-empty-p current)))
      (push current chunks))
    (nreverse chunks)))

(defun lispm-index--file-stamp (file)
  "Return cache stamp `(BUFFER-MODTICK-OR-MTIME SIZE)' for FILE."
  (if-let* ((buf (find-buffer-visiting file))
            ((lispm-buffer-current-p buf)))
      (with-current-buffer buf
        (list 'buf (buffer-chars-modified-tick) (buffer-size)))
    (when-let* ((attrs (file-attributes file)))
      (list (float-time (file-attribute-modification-time attrs))
            (file-attribute-size attrs)))))

(defun lispm-index--file-mtime (file)
  "Return float modification time of FILE, or 0.0."
  (or (when-let* ((attrs (file-attributes file)))
        (float-time (file-attribute-modification-time attrs)))
      0.0))

(defun lispm-index-parse-file-chunks (file &optional max-size source)
  "Parse FILE into chunk plists with `:id', `:file', `:title', `:keywords',
`:text', `:tokens', `:source', and `:mtime'."
  (let ((max-size (or max-size lispm-index-chunk-size))
        (text (lispm-file-text file))
        (org-p (string-suffix-p ".org" (downcase file)))
        (mtime (lispm-index--file-mtime file))
        sections chunks)
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (looking-at "#\\+\\([[:alnum:]_-]+\\):[ \t]*\\(.*\\)$")
        (forward-line 1))
      (let ((heading-re (if org-p "^\\(\\*+\\)[ \t]+\\(.*\\)$"
                          "^\\(#+\\)[ \t]+\\(.*\\)$"))
            (start (point))
            (title (file-name-base file))
            (keywords nil))
        (while (re-search-forward heading-re nil t)
          (let ((body (string-trim
                       (buffer-substring-no-properties start (match-beginning 0))))
                (next-line (match-string 2)))
            (unless (string-empty-p body)
              (push (list title keywords
                          (if org-p (org-unescape-code-in-string body) body))
                    sections))
            (if (and org-p
                     (string-match
                      "\\(.*?\\)[ \t]+:\\([[:alnum:]_@#%:]+\\):[ \t]*\\'"
                      next-line))
                (setq title (string-trim (match-string 1 next-line))
                      keywords (split-string (match-string 2 next-line) ":" t))
              (setq title (string-trim next-line)
                    keywords nil))
            (forward-line 1)
            (when org-p
              (while (looking-at "^[ \t]*:\\([[:alnum:]_-]+\\):[ \t]*\\(.*\\)$")
                (when (string-equal-ignore-case (match-string 1) "KEYWORDS")
                  (setq keywords
                        (append keywords
                                (split-string (match-string 2) "[, \t]+" t))))
                (forward-line 1)))
            (setq start (point))))
        (let ((body (string-trim
                     (buffer-substring-no-properties start (point-max)))))
          (unless (string-empty-p body)
            (push (list title keywords
                        (if org-p (org-unescape-code-in-string body) body))
                  sections)))))
    (pcase-dolist (`(,title ,keywords ,body) (nreverse sections))
      (dolist (piece (lispm-index-split-paragraphs body max-size))
        (let* ((full (concat title "\n" piece))
               (id (substring (secure-hash 'sha1 (concat file "\0" full)) 0 16)))
          (push (list :id id
                      :file file
                      :source source
                      :mtime mtime
                      :title title
                      :keywords (mapcar #'downcase keywords)
                      :text piece
                      :tokens (lispm-index-tokenize full))
                chunks))))
    (nreverse chunks)))

(defun lispm-index-file-chunks (file &optional max-size source)
  "Return cached or freshly parsed chunks for FILE (`MAX-SIZE', `SOURCE')."
  (let* ((max-size (or max-size lispm-index-chunk-size))
         (key (list (expand-file-name file) max-size source))
         (stamp (lispm-index--file-stamp file))
         (cached (and stamp (gethash key lispm-index--file-cache))))
    (if (and cached (equal (car cached) stamp))
        (mapcar #'copy-sequence (cdr cached))
      (let ((chunks (lispm-index-parse-file-chunks file max-size source)))
        (when stamp
          (when (>= (hash-table-count lispm-index--file-cache) 512)
            (clrhash lispm-index--file-cache))
          (puthash key (cons stamp chunks) lispm-index--file-cache))
        (mapcar #'copy-sequence chunks)))))

;;;; 3. BM25, cosine similarity, and hybrid rank fusion

(defun lispm-index-bm25-scores (query chunks)
  "Return alist `(CHUNK-ID . SCORE)' for CHUNKS against QUERY using Okapi BM25."
  (let* ((q-tokens (delete-dups (lispm-index-tokenize query)))
         (q-lower (downcase (string-trim (or query ""))))
         (n (max 1 (length chunks)))
         (total-dl (cl-loop for c in chunks sum (length (plist-get c :tokens))))
         (avgdl (/ (float (max 1 total-dl)) n))
         (df (make-hash-table :test #'equal))
         (k1 1.5)
         (b 0.75))
    (dolist (c chunks)
      (dolist (tok (delete-dups (copy-sequence (plist-get c :tokens))))
        (puthash tok (1+ (gethash tok df 0)) df)))
    (mapcar
     (lambda (c)
       (let* ((tokens (plist-get c :tokens))
              (dl (length tokens))
              (tf (make-hash-table :test #'equal))
              (score 0.0))
         (dolist (tok tokens)
           (puthash tok (1+ (gethash tok tf 0)) tf))
         (dolist (qt q-tokens)
           (let ((f (gethash qt tf 0)))
             (when (> f 0)
               (let* ((doc-freq (gethash qt df 0))
                      (idf (log (+ 1.0 (/ (+ (- n doc-freq) 0.5)
                                          (+ doc-freq 0.5)))))
                      (num (* f (+ k1 1.0)))
                      (den (+ f (* k1 (+ (- 1.0 b) (* b (/ (float dl) avgdl)))))))
                 (setq score (+ score (* idf (/ num den))))))))
         ;; Keyword/tag and title boosts.
         (dolist (kw (plist-get c :keywords))
           (when (and (not (string-empty-p kw)) (string-search kw q-lower))
             (setq score (+ score 5.0))))
         (let ((title-lower (downcase (or (plist-get c :title) ""))))
           (when (and (not (string-empty-p title-lower))
                      (not (string-empty-p q-lower))
                      (or (string-search title-lower q-lower)
                          (string-search q-lower title-lower)))
             (setq score (+ score 2.0))))
         ;; Apply optional caller-supplied boost (e.g., recall frequency/recency)
         ;; only when the chunk already has lexical relevance.
         (when (and (> score 0.0) (numberp (plist-get c :boost)))
           (setq score (+ score (plist-get c :boost))))
         (cons (plist-get c :id) score)))
     chunks)))

(defun lispm-index-cosine-similarity (v1 v2)
  "Return cosine similarity in `[-1.0, 1.0]' between numeric sequences V1, V2."
  (let ((dot 0.0) (n1 0.0) (n2 0.0)
        (len (min (length v1) (length v2))))
    (if (<= len 0)
        0.0
      (dotimes (i len)
        (let ((a (float (elt v1 i)))
              (b (float (elt v2 i))))
          (setq dot (+ dot (* a b))
                n1 (+ n1 (* a a))
                n2 (+ n2 (* b b)))))
      (if (or (zerop n1) (zerop n2))
          0.0
        (/ dot (* (sqrt n1) (sqrt n2)))))))

(defun lispm-index-rank (chunks bm25 emb limit)
  "Combine BM25 and EMB `(ID . SCORE)' alists over CHUNKS; take top LIMIT."
  (let* ((max-bm25 (max 1.0 (apply #'max 0.0 (mapcar #'cdr bm25))))
         (scored
          (cl-loop for c in chunks
                   for id = (plist-get c :id)
                   for b-score = (or (cdr (assoc id bm25)) 0.0)
                   for e-score = (cdr (assoc id emb))
                   for total = (if e-score
                                   (+ (* 0.6 e-score) (* 0.4 (/ b-score max-bm25)))
                                 b-score)
                   when (> total 0.0)
                   collect (plist-put (copy-sequence c) :score total))))
    (seq-take (sort scored (lambda (a b)
                             (let ((sa (plist-get a :score))
                                   (sb (plist-get b :score)))
                               (if (= sa sb)
                                   (> (or (plist-get a :mtime) 0.0)
                                      (or (plist-get b :mtime) 0.0))
                                 (> sa sb)))))
              limit)))

;;;; 4. Embeddings HTTP transport & `.rag-index.eld' cache

(defun lispm-index-parse-embeddings-json (text)
  "Parse an OpenAI-compatible `/embeddings' response JSON TEXT into vectors."
  (when (and (stringp text) (not (string-empty-p text)))
    (when-let* ((json (ignore-errors
                        (json-parse-string text :object-type 'alist
                                           :array-type 'list)))
                (data (alist-get 'data json)))
      (mapcar (lambda (item) (alist-get 'embedding item))
              (sort (copy-sequence data)
                    (lambda (a b) (< (or (alist-get 'index a) 0)
                                     (or (alist-get 'index b) 0))))))))

(defun lispm-index-embeddings-request-spec (backend model texts)
  "Return `(ENDPOINT CONFIG BODY)' for BACKEND and MODEL embeddings of TEXTS."
  (when-let* (((and backend model texts))
              (url (plist-get backend :url))
              (endpoint (concat (string-remove-suffix "/" url) "/embeddings"))
              (body (encode-coding-string
                     (json-serialize `((model . ,model)
                                       (input . ,(vconcat texts))))
                     'utf-8)))
    (let* ((key (ignore-errors (lispm-api-key backend)))
           (headers (append '("Content-Type: application/json")
                            (when key
                              (list (concat "Authorization: Bearer " key))))))
      (list endpoint (lispm-api-curl-config headers) body))))

(defun lispm-index-fetch-embeddings (backend model texts &optional timeout)
  "Fetch embeddings from BACKEND's `/embeddings' endpoint for MODEL and TEXTS."
  (when-let* ((spec (lispm-index-embeddings-request-spec backend model texts))
              (endpoint (nth 0 spec))
              (config (nth 1 spec))
              (body (nth 2 spec)))
    (let ((payload-file (make-temp-file "lispm-embed-" nil ".json"))
          (max-sec (number-to-string (or timeout lispm-index-embedding-timeout))))
      (unwind-protect
          (progn
            (let ((coding-system-for-write 'binary))
              (with-temp-file payload-file
                (set-buffer-multibyte nil)
                (insert body)))
            (with-temp-buffer
              (let ((out (current-buffer)))
                (with-temp-buffer
                  (insert config)
                  (let ((status (call-process-region
                                 (point-min) (point-max)
                                 lispm-curl-program nil (list out nil) nil
                                 "-sS" "--max-time" max-sec
                                 "--config" "-"
                                 "--data-binary" (concat "@" payload-file)
                                 endpoint)))
                    (when (eq status 0)
                      (lispm-index-parse-embeddings-json
                       (with-current-buffer out (buffer-string)))))))))
        (when (file-exists-p payload-file) (delete-file payload-file))))))

(defun lispm-index-fetch-embeddings-async (backend model texts callback
                                                   &optional timeout)
  "Asynchronously fetch embeddings from BACKEND for MODEL and TEXTS."
  (let ((spec (lispm-index-embeddings-request-spec backend model texts))
        (max-sec (number-to-string (or timeout lispm-index-embedding-timeout))))
    (if (not spec)
        (funcall callback nil)
      (pcase-let* ((`(,endpoint ,config ,body) spec)
                   (payload-file (make-temp-file "lispm-embed-" nil ".json"))
                   (started nil))
        (unwind-protect
            (progn
              (let ((coding-system-for-write 'binary))
                (with-temp-file payload-file
                  (set-buffer-multibyte nil)
                  (insert body)))
              (lispm-exec
               lispm-curl-program
               (list "-sS" "--max-time" max-sec
                     "--config" "-"
                     "--data-binary" (concat "@" payload-file)
                     endpoint)
               (lambda (exit output _errors)
                 (unwind-protect
                     (funcall callback
                              (and (eql exit 0)
                                   (lispm-index-parse-embeddings-json output)))
                   (when (file-exists-p payload-file)
                     (ignore-errors (delete-file payload-file)))))
               :input config)
              (setq started t))
          (unless started
            (when (file-exists-p payload-file)
              (ignore-errors (delete-file payload-file)))))))))

(defun lispm-index-read-cache (index-file)
  "Read persisted embedding hash table from INDEX-FILE, or return a fresh one."
  (or (and index-file (file-readable-p index-file)
           (ignore-errors
             (with-temp-buffer
               (insert-file-contents index-file)
               (let ((obj (read (current-buffer))))
                 (and (hash-table-p obj) obj)))))
      (make-hash-table :test #'equal)))

(defun lispm-index-write-cache (index-file cache)
  "Atomically write embedding CACHE hash table to INDEX-FILE."
  (when index-file
    (ignore-errors
      (make-directory (file-name-directory index-file) t)
      (let ((print-length nil)
            (print-level nil))
        (lispm-write-file-atomic index-file (prin1-to-string cache))))))

(defun lispm-index-query-key (backend model query)
  "Return cache lookup key for QUERY vector under BACKEND and MODEL."
  (list (plist-get backend :url) model query))

(defun lispm-index-cache-query-vec (backend model query vec)
  "Store query vector VEC under BACKEND, MODEL, and QUERY."
  (when vec
    (when (>= (hash-table-count lispm-index-query-cache) 64)
      (clrhash lispm-index-query-cache))
    (puthash (lispm-index-query-key backend model query)
             vec lispm-index-query-cache)))

(defun lispm-index-scores-from-cache (model chunks cache q-vec)
  "Compute cosine similarity alist for CHUNKS using MODEL, CACHE, and Q-VEC."
  (when q-vec
    (cl-loop for c in chunks
             for v = (gethash (concat model ":" (plist-get c :id)) cache)
             when v
             collect (cons (plist-get c :id)
                           (max 0.0 (lispm-index-cosine-similarity q-vec v))))))

(defun lispm-index-embedding-scores (index-file backend model query chunks)
  "Return `(CHUNK-ID . COSINE)' alist synchronously, caching in INDEX-FILE."
  (when (and backend model chunks)
    (let* ((cache (lispm-index-read-cache index-file))
           (missing (seq-filter
                     (lambda (c)
                       (not (gethash (concat model ":" (plist-get c :id)) cache)))
                     chunks))
           (dirty nil))
      (when missing
        (when-let* ((vecs (funcall lispm-embedding-function
                                   backend model
                                   (mapcar (lambda (c)
                                             (concat (plist-get c :title) "\n"
                                                     (plist-get c :text)))
                                           missing))))
          (cl-loop for c in missing
                   for v in vecs
                   when v
                   do (puthash (concat model ":" (plist-get c :id)) v cache)
                      (setq dirty t))))
      (when dirty
        (lispm-index-write-cache index-file cache))
      (when-let* ((q-vec (car (funcall lispm-embedding-function
                                       backend model (list query)))))
        (lispm-index-cache-query-vec backend model query q-vec)
        (lispm-index-scores-from-cache model chunks cache q-vec)))))

(cl-defun lispm-index-search (query chunks &key (limit 10) index-file backend model)
  "Rank CHUNKS against QUERY using hybrid BM25 + optional MODEL embeddings."
  (when chunks
    (let ((bm25 (lispm-index-bm25-scores query chunks))
          (emb (and backend model
                    (lispm-index-embedding-scores
                     index-file backend model query chunks))))
      (lispm-index-rank chunks bm25 emb limit))))

(defun lispm-index-embedding-scores-async (index-file backend model query
                                                      chunks callback)
  "Compute `(CHUNK-ID . COSINE)' non-blockingly and pass alist to CALLBACK."
  (if (not (and backend model chunks))
      (funcall callback nil)
    (if (not (eq lispm-embedding-function #'lispm-index-fetch-embeddings))
        (funcall callback
                 (lispm-index-embedding-scores index-file backend model query chunks))
      (let* ((cache (lispm-index-read-cache index-file))
             (missing (seq-filter
                       (lambda (c)
                         (not (gethash (concat model ":" (plist-get c :id)) cache)))
                       chunks))
             (q-vec (gethash (lispm-index-query-key backend model query)
                             lispm-index-query-cache)))
        (if (and (null missing) q-vec)
            (funcall callback
                     (lispm-index-scores-from-cache model chunks cache q-vec))
          (let ((texts (append (mapcar (lambda (c)
                                         (concat (plist-get c :title) "\n"
                                                 (plist-get c :text)))
                                       missing)
                               (unless q-vec (list query)))))
            (lispm-index-fetch-embeddings-async
             backend model texts
             (lambda (vecs)
               (let ((resolved-q q-vec)
                     (active cache))
                 (when vecs
                   (when missing
                     (let ((merged (lispm-index-read-cache index-file))
                           (dirty nil))
                       (cl-loop for c in missing
                                for v in vecs
                                when v
                                do (puthash (concat model ":" (plist-get c :id))
                                            v merged)
                                   (setq dirty t))
                       (when dirty
                         (lispm-index-write-cache index-file merged)
                         (setq active merged))))
                   (unless resolved-q
                     (setq resolved-q (nth (length missing) vecs))
                     (lispm-index-cache-query-vec backend model query resolved-q)))
                 (funcall callback
                          (and resolved-q
                               (lispm-index-scores-from-cache
                                model chunks active resolved-q))))))))))))

(cl-defun lispm-index-search-async (query chunks callback
                                          &key (limit 10) index-file backend model)
  "Rank CHUNKS against QUERY non-blockingly and pass top LIMIT to CALLBACK."
  (if (null chunks)
      (funcall callback nil)
    (let ((bm25 (lispm-index-bm25-scores query chunks)))
      (if (not (and backend model))
          (funcall callback (lispm-index-rank chunks bm25 nil limit))
        (lispm-index-embedding-scores-async
         index-file backend model query chunks
         (lambda (emb)
           (funcall callback (lispm-index-rank chunks bm25 emb limit))))))))

(provide 'lispm-index)

;;; lispm-index.el ends here
