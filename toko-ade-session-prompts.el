;;; toko-ade-session-prompts.el --- Reusable conversation starters -*- lexical-binding: t; -*-

(require 'toko)
(require 'toko-agent)
(require 'toko-library)
(require 'toko-thread)
(defvar toko-agent-skills nil "Optional configured agent skill names.")

(defcustom toko-ade-session-starters
  '(("Summarize" . "Summarize the conversation so far. Preserve decisions, open questions, and next actions.")
    ("Review" . "Review the following carefully. Identify concrete risks, evidence, and a practical next step.")
    ("Continue" . "Continue from the current context. State assumptions before acting and ask if a decision is blocked."))
  "Built-in prompt starters offered by `toko-ade-session'." :type '(alist :key-type string :value-type string) :group 'toko-ade-session)

(defun toko-ade-session-prompt-starter (card)
  "Create a follow-up in CARD's thread using a reusable prompt starter."
  (interactive (list (read-string "Parent card ID: ")))
  (let* ((label (completing-read "Prompt starter: " (mapcar #'car toko-ade-session-starters) nil t))
         (body (cdr (assoc label toko-ade-session-starters))))
    (unless (toko-thread-row card) (user-error "Card is not in a Toko thread"))
    (toko-thread card)
    (toko-thread-reply)
    (with-current-buffer "*toko reply*" (insert body))))

(defun toko-ade-session-ask-questions (card)
  "Prepare several questions as one editable follow-up in CARD's thread."
  (interactive (list (read-string "Thread card ID: ")))
  (let (questions question)
    (while (not (string-empty-p (setq question (read-string "Question (empty to finish): "))))
      (push question questions))
    (unless questions (user-error "Enter at least one question"))
    (toko-thread card)
    (toko-thread-reply)
    (with-current-buffer "*toko reply*"
      (insert "Questions for this session:\n\n"
              (mapconcat (lambda (q) (concat "- " q)) (nreverse questions) "\n")))))

(defun toko-ade-session-quoted-reply (card quote-card)
  "Prepare a reply in CARD's thread that quotes QUOTE-CARD."
  (interactive (list (read-string "Thread card ID: ") (read-string "Message to quote: ")))
  (let* ((message (toko-card quote-card))
         (body (plist-get message :body)))
    (unless message (user-error "Unknown message card: %s" quote-card))
    (toko-thread card)
    (toko-thread-reply)
    (with-current-buffer "*toko reply*"
      (insert (format "Replying to %s:\n\n#+begin_quote\n%s\n#+end_quote\n\n"
                      (plist-get message :title) body)))))

(defun toko-ade-session-completion-candidates ()
  "Return agent, skill and file token candidates from local Toko sources."
  (append (mapcar (lambda (a) (concat "@" (car a))) (toko-agent-list))
          (when (boundp 'toko-agent-skills)
            (mapcar (lambda (s) (concat "/" s)) toko-agent-skills))
          (when (boundp 'toko-skills)
            (mapcar (lambda (s) (concat "/" s)) toko-skills))))

(defun toko-ade-session-complete-at-point ()
  "Complete an @agent, /skill or file: token at point."
  (interactive)
  (let* ((end (point))
         (start (save-excursion
                  (skip-chars-backward "A-Za-z0-9_./@:-") (point)))
         (prefix (buffer-substring-no-properties start end)))
    (cond
     ((string-prefix-p "file:" prefix)
      (let ((file (read-file-name "File: " default-directory nil t (substring prefix 5))))
        (delete-region start end) (insert (concat "file:" file))))
     ((or (string-prefix-p "@" prefix) (string-prefix-p "/" prefix))
      (let ((choice (completing-read "Agent or skill: "
                                     (toko-ade-session-completion-candidates) nil t prefix)))
        (delete-region start end) (insert choice))))))

(with-eval-after-load 'toko-thread
  (define-key toko-thread-compose-mode-map (kbd "M-TAB") #'toko-ade-session-complete-at-point))

(provide 'toko-ade-session-prompts)
;;; toko-ade-session-prompts.el ends here
