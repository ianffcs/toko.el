;;; toko-ade-session-actions.el --- Inspect actions in Toko sessions -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'toko-agent)
(require 'toko-thread)
(require 'toko-term)
(require 'toko-history)
(require 'toko-ade-session-context)

(defun toko-ade-session--redact-action (text)
  "Replace likely private values in an action summary TEXT."
  (dolist (regexp toko-ade-session-private-patterns text)
    (setq text (replace-regexp-in-string regexp "[REDACTED]" text t))))

(defun toko-ade-session--tool-events (kind objects)
  "Return sanitized tool action summaries from session OBJECTS of KIND."
  (let (lines)
    (dolist (object objects)
      (if (eq kind 'claude)
          (when (equal (alist-get 'type object) "assistant")
            (let ((content (alist-get 'content (alist-get 'message object))))
              (dolist (part (and (listp content) content))
                (when (and (consp part) (equal (alist-get 'type part) "tool_use"))
                  (push (toko-ade-session--redact-action
                         (toko-agent-tool-line (alist-get 'name part) (alist-get 'input part)))
                        lines)))))
        (when (equal (alist-get 'type object) "tool_execution_start")
          (push (toko-ade-session--redact-action
                 (toko-agent-tool-line (alist-get 'toolName object) (alist-get 'args object)))
                lines))))
    (nreverse lines)))

(defun toko-ade-session--session-actions (agent session)
  "Return (STATUS . LINES) for the local provider transcript of AGENT SESSION."
  (let* ((kind (and (not (toko-agent--herdr-p agent))
                    (condition-case nil (plist-get (toko-agent--def agent) :kind) (error nil))))
         (file (and (memq kind '(claude pi)) (toko-agent--session-file kind session))))
    (cond
     ((not (memq kind '(claude pi))) (cons "No local provider action transcript for this agent." nil))
     ((not (and file (file-readable-p file))) (cons "Local provider session transcript is unavailable." nil))
     (t
      (condition-case err
          (let* ((objects (with-temp-buffer
                            (let ((coding-system-for-read 'utf-8))
                              (insert-file-contents file))
                            (toko-agent--json-lines (buffer-string))))
                 (lines (toko-ade-session--tool-events kind objects)))
            (cons (if lines (format "Provider transcript: %s" (file-name-nondirectory file))
                    "Provider transcript is available; no tool actions were recorded.")
                  lines))
        (error (cons (format "Could not read provider action history: %s"
                              (error-message-string err)) nil)))))))

(defun toko-ade-session-inspect-actions (card)
  "Inspect persisted Toko changes and provider action history.
CARD identifies the thread."
  (interactive (list (or (and (derived-mode-p 'toko-thread-mode) (toko-thread--card-at))
                         (read-string "Thread card ID: "))))
  (unless (toko-thread-row card) (user-error "Card is not in a Toko thread"))
  (let* ((messages (toko-thread-messages (toko-thread-path card)))
         (sessions (make-hash-table :test #'equal))
         (buffer (get-buffer-create "*Toko session actions*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Session action inspection\nThread card: %s\n\n" card))
        (dolist (message messages)
          (let* ((id (plist-get message :id))
                 (role (plist-get message :role))
                 (changes (and (equal role "answer") (toko-agent-card-changes id))))
            (when changes
              (insert (format "Answer %s: %d file(s) changed;\n  before %s\n  after  %s\n"
                              id (plist-get changes :files)
                              (plist-get changes :before) (plist-get changes :after)))
              (insert-text-button "Review recorded file diff"
                                  'action (lambda (_) (toko-review-changes id))
                                  'follow-link t)
              (insert "\n\n"))
            (when (and (equal role "answer")
                       (plist-get message :session)
                       (not (gethash (plist-get message :session) sessions)))
              (let* ((session (plist-get message :session))
                     (agent (plist-get message :agent))
                     (history (toko-ade-session--session-actions agent session)))
                (puthash session t sessions)
                (insert (format "Agent %s · answer %s · session %s\n%s\n"
                                (or agent "unknown") id session (car history)))
                (dolist (line (cdr history)) (insert "  " line "\n"))
                (insert "\n")))))
        (special-mode)))
    (pop-to-buffer buffer)
    buffer))

(provide 'toko-ade-session-actions)
;;; toko-ade-session-actions.el ends here
