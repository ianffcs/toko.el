;;; toko-ade-session.el --- Session workbench for Toko -*- lexical-binding: t; -*-

(require 'toko-thread)
(require 'toko-agent)
(require 'toko)
(require 'toko-ade-session-context)
(require 'toko-ade-session-actions)
(require 'toko-ade-session-prompts)

(defun toko-ade-session--note (card title prompt)
  "Create a linked Org note under CARD with TITLE and PROMPT text."
  (let* ((source (toko-card card))
         (id (toko-card-create :title title :format 'org
                               :body (format "* %s\n\n%s\n\n* Source\n\n[[toko:%s][%s]]\n"
                                             title prompt card (plist-get source :title))
                               :tags '("session" "note"))))
    (toko-thread-add id card "question")
    (message "Created linked Org note %s; no agent was contacted" id)
    id))

(defun toko-ade-session-compact (card)
  "Create a reviewed compaction note linked to CARD; never alter the thread."
  (interactive (list (read-string "Card ID to compact: ")))
  (let* ((preview (toko-ade-session-context-preview card))
         (buf (get-buffer-create "*Toko compaction review*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Review the conversation, then enter a concise summary below.\n\n" preview))
      (special-mode))
    (display-buffer buf)
    (let ((summary (read-string "Reviewed compact summary: ")))
      (when (string-empty-p summary) (user-error "Compaction summary cannot be empty"))
      (toko-ade-session--note card "Session compaction" summary))))

(defun toko-ade-session--select-cards ()
  "Select cards to include as decisions or evidence in a handoff."
  (let* ((ids (mapcar #'car (toko--select "SELECT id FROM cards ORDER BY updated DESC LIMIT 300")))
         (choices (mapcar (lambda (id) (cons (format "%s — %s" id (plist-get (toko-card id) :title)) id)) ids))
         (selected (completing-read-multiple "Notes, decisions or evidence (comma separated): " choices nil t)))
    (mapcar (lambda (choice)
              (or (cdr (assoc choice choices))
                  (cdr (assoc (car (split-string choice " — ")) choices)))) selected)))

(defun toko-ade-session-handoff (card &optional selected)
  "Create a linked handoff note with selected decisions or evidence cards."
  (interactive (list (read-string "Card ID to hand off: ")))
  (let* ((selected (or selected (toko-ade-session--select-cards)))
         (evidence (mapconcat (lambda (id)
                               (let ((note (toko-card id)))
                                 (format "** %s\n\n[[toko:%s][Open card]]\n\n%s"
                                         (plist-get note :title) id (plist-get note :body))))
                             selected "\n\n"))
         (text (format "Handoff\n\nSession context:\n%s\n\nSelected decisions and evidence:\n\n%s\n\nCurrent state:\n\nNext actions:\n"
                       (toko-ade-session-context-preview card 'chain) evidence)))
    (toko-ade-session--note card "Session handoff" text)))

(defun toko-ade-session-rewind (card &optional checkpoint)
  "Open a new fork of CARD's thread from a chosen earlier CHECKPOINT."
  (interactive (list (read-string "Thread card ID: ")))
  (let* ((chain (toko-thread-chain card))
         (choices (mapcar (lambda (id)
                            (cons (format "%s — %s" id (plist-get (toko-card id) :title)) id)) chain))
         (choice (or checkpoint
                     (cdr (assoc (completing-read "Fork from checkpoint: " choices nil t) choices)))))
    (unless choice (user-error "Choose a checkpoint"))
    (toko-thread choice)
    (toko-thread-fork choice)))

;;;###autoload
(defun toko-ade-session (&optional card)
  "Open a workbench for a Toko thread CARD without sending anything."
  (interactive)
  (let* ((card (or card (and (derived-mode-p 'toko-thread-mode) toko-thread--anchor)
                     (read-string "Thread card ID: ")))
         (action (completing-read
                  (format "Session %s: " card)
                  '("Open conversation" "Context breakdown" "Privacy preview"
                    "Inspect actions" "Growth warning" "Compare branches" "Compaction note"
                    "Handoff note" "Reusable prompt starter" "Ask multiple questions"
                    "Quoted reply" "Add attachment" "Rewind / fork") nil t)))
    (pcase action
      ("Open conversation" (toko-thread card))
      ("Context breakdown"
       (let* ((context (intern (completing-read "Send context: " '("card" "exchange" "chain") nil t)))
              (model (read-string "Model (capacity unknown unless configured): "))
              (ctx (toko-ade-session-context card context model)))
         (message "%s · %d messages · %d chars · ~%d tokens · %s capacity"
                  context (plist-get ctx :count) (plist-get ctx :characters)
                  (plist-get ctx :tokens)
                  (if (plist-get ctx :capacity) (number-to-string (plist-get ctx :capacity)) "unknown"))))
      ("Privacy preview"
       (toko-ade-session-privacy-preview
        card (intern (completing-read "Send context: " '("card" "exchange" "chain") nil t))
        (read-string "Model (capacity unknown unless configured): ")))
      ("Inspect actions" (toko-ade-session-inspect-actions card))
      ("Growth warning"
       (let* ((context (intern (completing-read "Send context: " '("card" "exchange" "chain") nil t)))
              (model (read-string "Model (capacity unknown unless configured): "))
              (ctx (toko-ade-session-context card context model)))
         (message (cond ((plist-get ctx :capacity-warning)
                         "~%d tokens reaches configured %s capacity of %d")
                        ((plist-get ctx :growth-warning)
                         "Conversation ~%d tokens exceeds growth threshold")
                        (t "Conversation ~%d tokens; model capacity %s"))
                  (plist-get ctx :tokens) model (or (plist-get ctx :capacity) "unknown"))))
      ("Compare branches" (toko-ade-session-compare card (read-string "Other branch card ID: ")))
      ("Compaction note" (toko-ade-session-compact card))
      ("Handoff note" (toko-ade-session-handoff card))
      ("Reusable prompt starter" (toko-ade-session-prompt-starter card))
      ("Ask multiple questions" (toko-ade-session-ask-questions card))
      ("Quoted reply" (toko-ade-session-quoted-reply card (read-string "Message card ID to quote: ")))
      ("Add attachment" (toko-thread card) (toko-thread-reply) (call-interactively #'toko-thread-insert-image))
      (_ (toko-ade-session-rewind card)))))

(provide 'toko-ade-session)
;;; toko-ade-session.el ends here
