;;; toko-ade-session.el --- Session workbench for Toko -*- lexical-binding: t; -*-

(require 'toko-thread)
(require 'toko-ade-session-context)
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
      (erase-buffer)
      (insert "Review the conversation, then enter a concise summary below.\n\n" preview)
      (special-mode))
    (display-buffer buf)
    (let ((summary (read-string "Reviewed compact summary: ")))
      (when (string-empty-p summary) (user-error "Compaction summary cannot be empty"))
      (toko-ade-session--note card "Session compaction" summary))))

(defun toko-ade-session-handoff (card)
  "Create an editable handoff note linked to CARD."
  (interactive (list (read-string "Card ID to hand off: ")))
  (let ((text (format "Handoff\n\nContext:\n%s\n\nCurrent state:\n\nDecisions:\n\nOpen questions:\n\nNext actions:\n"
                      (toko-ade-session-context-preview card))))
    (toko-ade-session--note card "Session handoff" text)))

(defun toko-ade-session-rewind (card)
  "Open CARD's thread and fork a new question from the selected earlier message."
  (interactive (list (read-string "Thread card ID: ")))
  (toko-thread card)
  (message "Move point to the checkpoint, then press f to fork there; existing messages remain intact"))

;;;###autoload
(defun toko-ade-session (&optional card)
  "Open a workbench for a Toko thread CARD without sending anything."
  (interactive)
  (let* ((card (or card (read-string "Thread card ID: ")))
         (action (completing-read
                  (format "Session %s: " card)
                  '("Open conversation" "Context breakdown" "Privacy preview"
                    "Growth warning" "Compare branches" "Compaction note"
                    "Handoff note" "Reusable prompt starter" "Ask multiple questions"
                    "Quoted reply" "Rewind / fork") nil t)))
    (pcase action
      ("Open conversation" (toko-thread card))
      ("Context breakdown"
       (let ((ctx (toko-ade-session-context card)))
         (message "%d messages · %d chars · ~%d tokens"
                  (plist-get ctx :count) (plist-get ctx :characters) (plist-get ctx :tokens))))
      ("Privacy preview" (toko-ade-session-privacy-preview card))
      ("Growth warning"
       (let ((ctx (toko-ade-session-context card)))
         (message (if (plist-get ctx :growth-warning)
                      "Conversation ~%d tokens; review or compact before continuing"
                    "Conversation ~%d tokens; below growth threshold")
                  (plist-get ctx :tokens))))
      ("Compare branches" (toko-ade-session-compare card (read-string "Other branch card ID: ")))
      ("Compaction note" (toko-ade-session-compact card))
      ("Handoff note" (toko-ade-session-handoff card))
      ("Reusable prompt starter" (toko-ade-session-prompt-starter card))
      ("Ask multiple questions" (toko-ade-session-ask-questions card))
      ("Quoted reply" (toko-ade-session-quoted-reply card (read-string "Message card ID to quote: ")))
      (_ (toko-ade-session-rewind card)))))

(provide 'toko-ade-session)
;;; toko-ade-session.el ends here
