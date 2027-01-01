;;; lispm-openai-responses.el --- The OpenAI Responses API shape  -*- lexical-binding: t; -*-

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

;; Translates LispM's canonical Messages-shape conversations to and from
;; the OpenAI Responses API (`/responses'), used by OpenAI Codex
;; subscriptions (`https://chatgpt.com/backend-api/codex') and other
;; Responses-compatible endpoints.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-core)
(require 'lispm-openai)

;;;; Requests

(defun lispm-openai-responses--string (value)
  "Return VALUE if it is a non-empty string, else nil."
  (and (stringp value) (not (string-empty-p value)) value))

(defun lispm-openai-responses--tool (tool)
  "Convert Messages-shape TOOL into a Responses API function tool."
  `((type . "function")
    (name . ,(alist-get 'name tool))
    (description . ,(alist-get 'description tool))
    (parameters . ,(alist-get 'input_schema tool))
    (strict . :false)))

(defun lispm-openai-responses--blocks (message)
  "Return content blocks of Messages-shape MESSAGE as a list."
  (let ((content (alist-get 'content message)))
    (if (stringp content)
        (list `((type . "text") (text . ,content)))
      (append content nil))))

(defun lispm-openai-responses--text (blocks)
  "Join text BLOCKS with blank lines, or return nil."
  (let ((texts (delq nil (mapcar (lambda (b)
                                   (and (equal (alist-get 'type b) "text")
                                        (alist-get 'text b)))
                                 blocks))))
    (and texts (string-join texts "\n\n"))))

(defun lispm-openai-responses--result-text (block)
  "Return tool_result BLOCK content as a plain string."
  (let* ((content (alist-get 'content block))
         (text (if (stringp content)
                   content
                 (or (lispm-openai-responses--text (append content nil)) ""))))
    (if (eq (alist-get 'is_error block) t) (concat "Error: " text) text)))

(defun lispm-openai-responses--result-images (block)
  "Return any nested image blocks inside tool_result BLOCK."
  (let ((content (alist-get 'content block)))
    (when (or (vectorp content) (listp content))
      (delq nil (mapcar (lambda (b)
                          (and (consp b)
                               (equal (alist-get 'type b) "image")
                               b))
                        (append content nil))))))

(defun lispm-openai-responses--image-part (block)
  "Convert image BLOCK into a Responses API `input_image' part."
  (let ((source (alist-get 'source block)))
    `((type . "input_image")
      (image_url . ,(format "data:%s;base64,%s"
                            (alist-get 'media_type source)
                            (alist-get 'data source))))))

(defun lispm-openai-responses--input (messages)
  "Convert Messages-shape MESSAGES into a list of Responses API input items."
  (let (out)
    (dolist (message messages)
      (let ((blocks (lispm-openai-responses--blocks message)))
        (if (equal (alist-get 'role message) "assistant")
            (progn
              (when-let* ((text (lispm-openai-responses--text blocks)))
                (push `((role . "assistant")
                        (content . [((type . "output_text") (text . ,text))]))
                      out))
              (dolist (b blocks)
                (when (equal (alist-get 'type b) "tool_use")
                  (push `((type . "function_call")
                          (call_id . ,(alist-get 'id b))
                          (name . ,(alist-get 'name b))
                          (arguments . ,(lispm-json-encode (alist-get 'input b))))
                        out))))
          (let (parts)
            (dolist (b blocks)
              (pcase (alist-get 'type b)
                ("tool_result"
                 (push `((type . "function_call_output")
                         (call_id . ,(alist-get 'tool_use_id b))
                         (output . ,(lispm-openai-responses--result-text b)))
                       out)
                 (dolist (img (lispm-openai-responses--result-images b))
                   (push (lispm-openai-responses--image-part img) parts)))
                ("text"
                 (when-let* ((text (lispm-openai-responses--string (alist-get 'text b))))
                   (push `((type . "input_text") (text . ,text)) parts)))
                ("image"
                 (push (lispm-openai-responses--image-part b) parts))))
            (when parts
              (push `((role . "user") (content . ,(vconcat (nreverse parts)))) out))))))
    (nreverse out)))

(defun lispm-openai-responses-request (backend model effort system tools messages)
  "Build a Responses API request envelope for BACKEND.
MODEL, EFFORT, and SYSTEM are strings; TOOLS and MESSAGES are lists of
alists in Messages shape.  Returns a `lispm-api-envelope'."
  (let* ((features (plist-get backend :features))
         (stream (memq 'streaming features))
         (limit (if (plist-member backend :max-tokens)
                    (plist-get backend :max-tokens)
                  lispm-max-tokens)))
    (lispm-api-make-envelope
     `((model . ,model)
       (instructions . ,(or system ""))
       (store . :false)
       (stream . ,(if stream t :false))
       ,@(when limit `((max_output_tokens . ,limit)))
       ,@(and (or (memq 'reasoning-effort features)
                  (plist-member backend :efforts))
              (lispm-openai-responses--string effort)
              `((reasoning (effort . ,effort))))
       ,@(and tools `((tools . ,(vconcat (mapcar #'lispm-openai-responses--tool tools)))))
       (input . ,(vconcat (lispm-openai-responses--input messages)))))))

(defun lispm-openai-responses-headers (key &optional extra-headers)
  "Return HTTP headers for a Responses API request with KEY and EXTRA-HEADERS."
  (lispm-openai-headers key extra-headers))

;;;; Responses & Streaming

(defun lispm-openai-responses--usage (usage)
  "Convert Responses API USAGE alist into Messages-shape usage."
  (when (consp usage)
    (let* ((details (alist-get 'input_tokens_details usage))
           (input (alist-get 'input_tokens usage))
           (cached (and (consp details) (alist-get 'cached_tokens details)))
           (cached (and (numberp cached) cached)))
      `((input_tokens . ,(if (and cached (numberp input)) (- input cached) input))
        (output_tokens . ,(alist-get 'output_tokens usage))
        ,@(and cached `((cache_read_input_tokens . ,cached)))))))

(defun lispm-openai-responses--error (err)
  "Normalize Responses error ERR into `((type . ...) (message . ...))'."
  (if (consp err)
      `((type . ,(or (lispm-openai-responses--string (alist-get 'type err))
                     (lispm-openai-responses--string (alist-get 'code err))
                     "api_error"))
        (message . ,(or (lispm-openai-responses--string (alist-get 'message err)) "")))
    `((type . "api_error") (message . ,(format "%s" err)))))

(defun lispm-openai-responses--incomplete-reason (obj)
  "Return `incomplete_details.reason' from Responses object OBJ, or nil."
  (let ((details (and (consp obj) (alist-get 'incomplete_details obj))))
    (and (consp details)
         (lispm-openai-responses--string (alist-get 'reason details)))))

(defun lispm-openai-responses--build-message
    (reasoning text calls status usage &optional refusal-p incomplete-reason)
  "Build a Messages-shape response from REASONING, TEXT, CALLS, STATUS, USAGE.
When REFUSAL-P is non-nil or INCOMPLETE-REASON is \"content_filter\",
report `stop_reason' as \"refusal\"."
  (let ((n 0) content invalid)
    (when (lispm-openai-responses--string reasoning)
      (push (lispm-thought-block reasoning nil t) content))
    (when (lispm-openai-responses--string text)
      (push `((type . "text") (text . ,text)) content))
    (pcase-dolist (`(,id ,name ,arguments) calls)
      (let* ((id (or (lispm-openai-responses--string id)
                     (format "call_%08x%d" (random #xffffffff) n)))
             (json (string-trim (or arguments "")))
             (input (if (string-empty-p json)
                        nil
                      (condition-case nil (lispm-json-decode json) (error :invalid)))))
        (unless (listp input)
          (push id invalid)
          (setq input nil))
        (push `((type . "tool_use") (id . ,id) (name . ,(or name "")) (input . ,input))
              content)
        (cl-incf n)))
    `((role . "assistant")
      (content . ,(vconcat (nreverse content)))
      (stop_reason . ,(cond ((or refusal-p (equal incomplete-reason "content_filter"))
                             "refusal")
                            ((equal status "incomplete") "max_tokens")
                            (calls "tool_use")
                            (t "end_turn")))
      (usage ,@(lispm-openai-responses--usage usage))
      (lispm-invalid . ,invalid))))

(defun lispm-openai-responses-whole (json)
  "Decode non-streamed Responses API JSON object into a Messages-shape message."
  (when (and (consp json)
             (not (equal (alist-get 'status json) "failed"))
             (let ((err (alist-get 'error json)))
               (or (null err) (eq err :null))))
    (let ((output (alist-get 'output json))
          texts thoughts calls refusal-p)
      (when (vectorp output)
        (seq-doseq (item output)
          (pcase (alist-get 'type item)
            ("message"
             (let ((parts (alist-get 'content item)))
               (when (vectorp parts)
                 (seq-doseq (p parts)
                   (pcase (alist-get 'type p)
                     ((or "output_text" "text")
                      (when-let* ((t1 (lispm-openai-responses--string (alist-get 'text p))))
                        (push t1 texts)))
                     ("refusal"
                      (setq refusal-p t)
                      (when-let* ((r1 (lispm-openai-responses--string
                                       (or (alist-get 'refusal p)
                                           (alist-get 'text p)))))
                        (push r1 texts))))))))
            ("reasoning"
             (let ((summary (alist-get 'summary item)))
               (when (vectorp summary)
                 (seq-doseq (s summary)
                   (when-let* ((t1 (lispm-openai-responses--string (alist-get 'text s))))
                     (push t1 thoughts))))))
            ("function_call"
             (let ((args (alist-get 'arguments item)))
               (push (list (or (alist-get 'call_id item) (alist-get 'id item))
                           (alist-get 'name item)
                           (if (stringp args) args (lispm-json-encode args)))
                     calls)))))
        (lispm-openai-responses--build-message
         (and thoughts (string-join (nreverse thoughts) "\n"))
         (and texts (string-join (nreverse texts) ""))
         (nreverse calls)
         (alist-get 'status json)
         (alist-get 'usage json)
         refusal-p
         (lispm-openai-responses--incomplete-reason json))))))

(cl-defstruct (lispm-openai-responses-stream
               (:constructor lispm-openai-responses-stream-create)
               (:copier nil))
  "Decoding state of an OpenAI Responses API event stream."
  (pending "")
  started
  text
  refusal
  reasoning
  (calls (make-hash-table :test #'equal)) ; item-id -> (CALL-ID NAME CHUNKS)
  call-order                              ; reversed list of item-ids
  status incomplete-reason usage error done)

(defun lispm-openai-responses--reconcile-call-item (stream item)
  "Reconcile a completed `function_call' ITEM into STREAM."
  (when (and (consp item) (equal (alist-get 'type item) "function_call"))
    (let* ((tbl (lispm-openai-responses-stream-calls stream))
           (item-id (or (alist-get 'id item) (alist-get 'call_id item)
                        (format "fc_%d" (hash-table-count tbl))))
           (call-id (or (alist-get 'call_id item) item-id))
           (name (or (alist-get 'name item) ""))
           (raw-args (alist-get 'arguments item))
           (args (cond ((stringp raw-args) raw-args)
                       ((consp raw-args) (lispm-json-encode raw-args))))
           (entry (gethash item-id tbl)))
      (if entry
          (progn
            (when (lispm-openai-responses--string call-id)
              (setf (nth 0 entry) call-id))
            (when (lispm-openai-responses--string name)
              (setf (nth 1 entry) name))
            (when (lispm-openai-responses--string args)
              (setf (nth 2 entry) (list args))))
        (push item-id (lispm-openai-responses-stream-call-order stream))
        (puthash item-id (list call-id name (and (lispm-openai-responses--string args)
                                                 (list args)))
                 tbl)))))

(defun lispm-openai-responses-feed (stream chunk &optional on-delta)
  "Feed CHUNK of a Responses API SSE stream into STREAM, notifying ON-DELTA."
  (pcase-let ((`(,events . ,rest)
               (lispm-sse-split (concat (lispm-openai-responses-stream-pending stream) chunk))))
    (setf (lispm-openai-responses-stream-pending stream) rest)
    (dolist (data events)
      (if (equal (string-trim data) "[DONE]")
          (setf (lispm-openai-responses-stream-done stream) t)
        (lispm-openai-responses--event stream (lispm-json-decode data) on-delta)))))

(defun lispm-openai-responses--event (stream ev on-delta)
  "Apply decoded SSE event EV to STREAM, reporting deltas to ON-DELTA."
  (setf (lispm-openai-responses-stream-started stream) t)
  (let ((type (alist-get 'type ev)))
    (pcase type
      ("response.output_text.delta"
       (when-let* ((delta (lispm-openai-responses--string (alist-get 'delta ev))))
         (push delta (lispm-openai-responses-stream-text stream))
         (when on-delta (funcall on-delta 'text delta))))
      ("response.refusal.delta"
       (setf (lispm-openai-responses-stream-refusal stream) t)
       (when-let* ((delta (lispm-openai-responses--string (alist-get 'delta ev))))
         (push delta (lispm-openai-responses-stream-text stream))
         (when on-delta (funcall on-delta 'text delta))))
      ((or "response.reasoning_summary_text.delta" "response.reasoning_text.delta")
       (when-let* ((delta (lispm-openai-responses--string (alist-get 'delta ev))))
         (push delta (lispm-openai-responses-stream-reasoning stream))
         (when on-delta (funcall on-delta 'thinking delta))))
      ("response.output_item.added"
       (let ((item (alist-get 'item ev)))
         (when (and (consp item) (equal (alist-get 'type item) "function_call"))
           (let* ((item-id (or (alist-get 'id item) (alist-get 'call_id item)
                               (format "fc_%d" (hash-table-count
                                                (lispm-openai-responses-stream-calls stream)))))
                  (call-id (or (alist-get 'call_id item) item-id))
                  (name (or (alist-get 'name item) "")))
             (unless (gethash item-id (lispm-openai-responses-stream-calls stream))
               (push item-id (lispm-openai-responses-stream-call-order stream))
               (puthash item-id (list call-id name nil)
                        (lispm-openai-responses-stream-calls stream))
               (when (and on-delta (not (string-empty-p name)))
                 (funcall on-delta 'tool name)))))))
      ("response.function_call_arguments.delta"
       (let* ((item-id (or (alist-get 'item_id ev)
                           (car (lispm-openai-responses-stream-call-order stream))))
              (entry (and item-id (gethash item-id (lispm-openai-responses-stream-calls stream))))
              (delta (lispm-openai-responses--string (alist-get 'delta ev))))
         (when (and entry delta)
           (push delta (nth 2 entry))
           (when on-delta
             (funcall on-delta 'tool-input
                      (list :id (nth 0 entry)
                            :name (nth 1 entry)
                            :json (apply #'concat (reverse (nth 2 entry)))))))))
      ("response.function_call_arguments.done"
       (let* ((item-id (or (alist-get 'item_id ev)
                           (car (lispm-openai-responses-stream-call-order stream))))
              (entry (and item-id (gethash item-id (lispm-openai-responses-stream-calls stream))))
              (args (lispm-openai-responses--string (alist-get 'arguments ev))))
         (when (and entry args)
           (setf (nth 2 entry) (list args)))))
      ("response.output_item.done"
       (lispm-openai-responses--reconcile-call-item stream (alist-get 'item ev)))
      ((or "response.completed" "response.incomplete")
       (let ((resp (alist-get 'response ev)))
         (when (consp resp)
           (setf (lispm-openai-responses-stream-usage stream) (alist-get 'usage resp)
                 (lispm-openai-responses-stream-status stream)
                 (or (alist-get 'status resp)
                     (and (equal type "response.incomplete") "incomplete"))
                 (lispm-openai-responses-stream-incomplete-reason stream)
                 (lispm-openai-responses--incomplete-reason resp))
           (when-let* ((output (alist-get 'output resp))
                       ((vectorp output)))
             (seq-doseq (item output)
               (lispm-openai-responses--reconcile-call-item stream item))))
         (when (and (equal type "response.incomplete")
                    (not (lispm-openai-responses-stream-status stream)))
           (setf (lispm-openai-responses-stream-status stream) "incomplete"))
         (setf (lispm-openai-responses-stream-done stream) t)))
      ("response.failed"
       (let* ((resp (alist-get 'response ev))
              (err (and (consp resp) (alist-get 'error resp))))
         (setf (lispm-openai-responses-stream-error stream)
               (lispm-openai-responses--error (or err "Response failed")))))
      ("error"
       (setf (lispm-openai-responses-stream-error stream)
             (lispm-openai-responses--error (or (alist-get 'error ev) ev)))))))

(defun lispm-openai-responses-complete-p (stream)
  "Return non-nil when Responses API STREAM finished cleanly."
  (and (lispm-openai-responses-stream-done stream) t))

(defun lispm-openai-responses-result (stream)
  "Return the final Messages-shape assistant message accumulated in STREAM."
  (let* ((calls-tbl (lispm-openai-responses-stream-calls stream))
         (calls (mapcar (lambda (item-id)
                          (pcase-let ((`(,call-id ,name ,chunks) (gethash item-id calls-tbl)))
                            (list call-id name (apply #'concat (nreverse (copy-sequence chunks))))))
                        (reverse (lispm-openai-responses-stream-call-order stream)))))
    (lispm-openai-responses--build-message
     (and (lispm-openai-responses-stream-reasoning stream)
          (apply #'concat (reverse (lispm-openai-responses-stream-reasoning stream))))
     (and (lispm-openai-responses-stream-text stream)
          (apply #'concat (reverse (lispm-openai-responses-stream-text stream))))
     calls
     (lispm-openai-responses-stream-status stream)
     (lispm-openai-responses-stream-usage stream)
     (lispm-openai-responses-stream-refusal stream)
     (lispm-openai-responses-stream-incomplete-reason stream))))

(provide 'lispm-openai-responses)
;;; lispm-openai-responses.el ends here
