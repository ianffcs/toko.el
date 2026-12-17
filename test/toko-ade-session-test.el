;;; toko-ade-session-test.el --- Session workbench tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'toko-test (expand-file-name "toko-test" (file-name-directory (macroexp-file-name))))
(require 'toko-queue)
(require 'toko-ade-session)

(ert-deftest toko-ade-session-context-breakdown-and-warning ()
  (toko-test--with-db
    (let* ((q (toko-card-create :title "Question" :body (make-string 120 ?x)))
           (a (toko-card-create :title "Answer" :body "done")))
      (toko-thread-add q nil "question")
      (toko-thread-add a q "answer" "claude" "session")
      (let* ((toko-ade-session-growth-threshold 2)
            (ctx (toko-ade-session-context a)))
        (should (= 2 (plist-get ctx :count)))
        (should (= 31 (plist-get ctx :tokens)))
        (should (plist-get ctx :growth-warning))
        (should (string-match-p "growth warning" (toko-ade-session-context-preview a)))))))

(ert-deftest toko-ade-session-privacy-flags-likely-secrets ()
  (should (member "person@example.com"
                  (toko-ade-session-privacy-flags "mail person@example.com and nothing else")))
  (should-not (toko-ade-session-privacy-flags "ordinary project notes")))

(ert-deftest toko-ade-session-linked-handoff-is-reviewable-note ()
  (toko-test--with-db
    (let ((q (toko-card-create :title "Question" :body "Need handoff")))
      (toko-thread-add q nil "question")
      (let ((note (toko-ade-session--note q "Session handoff" "Open questions: none")))
        (should (equal q (toko-thread-parent note)))
        (should (eq 'org (plist-get (toko-card note) :format)))
        (should (string-match-p "Open questions" (plist-get (toko-card note) :body)))))))

(provide 'toko-ade-session-test)
;;; toko-ade-session-test.el ends here
