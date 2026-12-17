;;; toko-ade-session-context.el --- Review context for Toko sessions -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'toko-thread)
(require 'toko-agent)

(defgroup toko-ade-session nil "Toko agent session workbench." :group 'toko)
(defcustom toko-ade-session-growth-threshold 24000
  "Estimated tokens at which to warn about conversation growth." :type 'integer :group 'toko-ade-session)
(defcustom toko-ade-session-model-capacities nil
  "Optional alist of (MODEL . TOKENS) capacity values maintained by the operator.
A model without a configured value is reported as unknown."
  :type '(alist :key-type string :value-type integer) :group 'toko-ade-session)
(defcustom toko-ade-session-private-patterns
  '("\\b[A-Z0-9._%+-]+@[A-Z0-9.-]+\\.[[:alpha:]]\\{2,\\}\\b"
    "\\b\\(?:sk-[A-Za-z0-9_-]\\{12,\\}\\|gh[pousr]_[A-Za-z0-9_]+\\)\\b"
    "\\b\\(?:password\\|secret\\|token\\)[:=][^ \t\n]+")
  "Regexps used to flag likely secrets in a session preview." :type '(repeat string))

(defun toko-ade-session--tokens (text)
  "Estimate tokens in TEXT with the rough four characters per token rule."
  (ceiling (/ (float (length (or text ""))) 4)))

(defun toko-ade-session-context (card &optional context model)
  "Return exact prompt metrics for CARD and CONTEXT, with MODEL capacity if known."
  (let* ((context (or context 'chain))
         (prompt (toko-agent-context-prompt card context))
         (tokens (toko-ade-session--tokens prompt))
         (capacity (and model (cdr (assoc model toko-ade-session-model-capacities)))))
    (list :card card :context context :model model :prompt prompt
          :messages (mapcar (lambda (id)
                              (let ((m (toko-card id)))
                                (list :card id :title (plist-get m :title)
                                      :role (or (plist-get (toko-thread-row id) :role) "question")
                                      :tokens (toko-ade-session--tokens
                                               (toko-agent-prompt (toko-card id))))))
                            (toko-agent--context-cards card context))
          :count (length (toko-agent--context-cards card context))
          :characters (length prompt) :tokens tokens :capacity capacity
          :growth-warning (> tokens toko-ade-session-growth-threshold)
          :capacity-warning (and capacity (>= tokens capacity)))))

(defun toko-ade-session-context-preview (card &optional context model)
  "Return a preview of the exact Toko send payload for CARD and CONTEXT."
  (let* ((ctx (toko-ade-session-context card context model))
         (prompt (plist-get ctx :prompt))
         (capacity (plist-get ctx :capacity)))
    (concat (format "Send context: %s · %d messages · %d chars · ~%d tokens · model %s · capacity %s%s\n\n"
                    (plist-get ctx :context) (plist-get ctx :count)
                    (plist-get ctx :characters) (plist-get ctx :tokens)
                    (or model "unspecified") (if capacity (number-to-string capacity) "unknown")
                    (if (plist-get ctx :growth-warning) " · growth warning" ""))
            prompt)))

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

(defun toko-ade-session-privacy-preview (card &optional context model)
  "Show the context preview and identify likely sensitive text."
  (interactive (list (or (and (derived-mode-p 'toko-thread-mode)
                              (toko-thread--card-at))
                         (read-string "Card ID: "))))
  (let* ((text (toko-ade-session-context-preview card context model))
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
