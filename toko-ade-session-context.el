;;; toko-ade-session-context.el --- Review context for Toko sessions -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'toko-thread)

(defgroup toko-ade-session nil "Toko agent session workbench." :group 'toko)
(defcustom toko-ade-session-growth-threshold 24000
  "Estimated tokens at which to warn about conversation growth." :type 'integer)
(defcustom toko-ade-session-private-patterns
  '("\\b[A-Z0-9._%+-]+@[A-Z0-9.-]+\\.[[:alpha:]]\\{2,\\}\\b"
    "\\b\\(?:sk-[A-Za-z0-9_-]\\{12,\\}\\|gh[pousr]_[A-Za-z0-9_]+\\)\\b"
    "\\b\\(?:password\\|secret\\|token\\)[:=][^ \t\n]+")
  "Regexps used to flag likely secrets in a session preview." :type '(repeat string))

(defun toko-ade-session--tokens (text)
  "Estimate tokens in TEXT with the rough four characters per token rule."
  (ceiling (/ (float (length (or text ""))) 4)))

(defun toko-ade-session-context (card)
  "Return a context breakdown plist for CARD's current conversation."
  (let* ((ids (toko-thread-path card))
         (messages (toko-thread-messages ids))
         (rows (mapcar (lambda (m)
                         (list :card (plist-get m :id)
                               :title (plist-get m :title)
                               :role (plist-get m :role)
                               :characters (length (or (plist-get m :body) ""))
                               :tokens (toko-ade-session--tokens (plist-get m :body))))
                       messages))
         (chars (apply #'+ (mapcar (lambda (r) (plist-get r :characters)) rows)))
         (tokens (apply #'+ (mapcar (lambda (r) (plist-get r :tokens)) rows))))
    (list :card card :messages rows :count (length rows) :characters chars
          :tokens tokens :growth-warning (> tokens toko-ade-session-growth-threshold))))

(defun toko-ade-session-context-preview (card)
  "Return a reviewable text preview of CARD's conversation context."
  (let ((ctx (toko-ade-session-context card)))
    (concat (format "Context: %d messages · %d chars · ~%d tokens%s\n\n"
                    (plist-get ctx :count) (plist-get ctx :characters)
                    (plist-get ctx :tokens)
                    (if (plist-get ctx :growth-warning) " · growth warning" ""))
            (mapconcat (lambda (id)
                         (let ((m (toko-card id)))
                           (format "## %s\n%s" (plist-get m :title) (plist-get m :body))))
                       (toko-thread-path card) "\n\n"))))

(defun toko-ade-session-privacy-flags (text)
  "Return likely sensitive substrings found in TEXT, without changing it."
  (let (found)
    (dolist (regexp toko-ade-session-private-patterns)
      (let ((case-fold-search t))
       (with-temp-buffer
        (insert text)
        (goto-char (point-min))
        (while (re-search-forward regexp nil t)
          (push (match-string-no-properties 0) found)))))
    (delete-dups (nreverse found))))

(defun toko-ade-session-privacy-preview (card)
  "Show the context preview and identify likely sensitive text."
  (interactive (list (or (and (derived-mode-p 'toko-thread-mode)
                              (toko-thread--card-at))
                         (read-string "Card ID: "))))
  (let* ((text (toko-ade-session-context-preview card))
         (flags (toko-ade-session-privacy-flags text)))
    (with-current-buffer (get-buffer-create "*Toko session context*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text "\n\nPrivacy scan: "
                (if flags (format "%d likely sensitive match(es)" (length flags)) "no likely secrets found")
                (if flags (concat "\n" (mapconcat (lambda (x) (concat "• " x)) flags "\n")) "")
                "\n\nThis is a local preview. Nothing has been sent.")
        (special-mode))
      (pop-to-buffer (current-buffer)))))

(defun toko-ade-session-compare (left right)
  "Display a side-by-side summary of LEFT and RIGHT conversation branches."
  (interactive (list (read-string "First card ID: ") (read-string "Second card ID: ")))
  (let ((a (toko-ade-session-context left)) (b (toko-ade-session-context right)))
    (with-current-buffer (get-buffer-create "*Toko session comparison*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Branch comparison\n\n%s: %d messages, ~%d tokens\n%s: %d messages, ~%d tokens\n\n"
                        left (plist-get a :count) (plist-get a :tokens)
                        right (plist-get b :count) (plist-get b :tokens)))
        (dolist (pair `((,left . ,a) (,right . ,b)))
          (insert (format "## %s\n" (car pair)))
          (dolist (row (plist-get (cdr pair) :messages))
            (insert (format "- %s [%s, ~%d tokens]\n" (plist-get row :title)
                            (plist-get row :role) (plist-get row :tokens))))
          (insert "\n"))
        (special-mode))
      (pop-to-buffer (current-buffer)))))

(provide 'toko-ade-session-context)
;;; toko-ade-session-context.el ends here
