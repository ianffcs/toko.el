;;; toko-ade-session-prompts.el --- Reusable conversation starters -*- lexical-binding: t; -*-

(require 'toko)
(require 'toko-agent)
(require 'toko-library)
(require 'toko-thread)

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

(defun toko-ade-session-completion-candidates ()
  "Return agent and skill completion candidates using Toko's installed catalogues."
  (append (mapcar (lambda (a) (concat "@" (car a))) (toko-agent-list))
          (when (boundp 'toko-agent-skills)
            (mapcar (lambda (s) (concat "/" s)) toko-agent-skills))))

(defun toko-ade-session-complete-at-point ()
  "Complete an @agent or /skill token at point."
  (interactive)
  (let* ((bounds (bounds-of-thing-at-point 'symbol))
         (start (or (car bounds) (point)))
         (end (or (cdr bounds) (point)))
         (prefix (buffer-substring-no-properties start end)))
    (when (or (string-prefix-p "@" prefix) (string-prefix-p "/" prefix))
      (let ((choice (completing-read "Agent or skill: "
                                     (toko-ade-session-completion-candidates) nil t prefix)))
        (delete-region start end) (insert choice)))))

(provide 'toko-ade-session-prompts)
;;; toko-ade-session-prompts.el ends here
