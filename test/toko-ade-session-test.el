;;; toko-ade-session-test.el --- Session workbench tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'toko-test (expand-file-name "toko-test" (file-name-directory (macroexp-file-name))))
(require 'toko-queue)
(require 'toko-herdr-agent)
(require 'toko-ui)
(require 'toko-remind)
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
        (should (= (ceiling (/ (float (length (toko-agent-context-prompt a 'chain))) 4))
                   (plist-get ctx :tokens)))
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

(ert-deftest toko-ade-session-multiple-questions-are-prepared-not-sent ()
  (let ((buffer (get-buffer-create "*toko reply*"))
        (answers '("First?" "Second?" "")))
    (unwind-protect
        (cl-letf (((symbol-function 'toko-thread) (lambda (_) nil))
                  ((symbol-function 'toko-thread-reply) (lambda () nil))
                  ((symbol-function 'read-string) (lambda (&rest _) (prog1 (car answers) (setq answers (cdr answers)))))
                  ((symbol-function 'toko-thread-send) (lambda () (ert-fail "must not send"))))
          (with-current-buffer buffer (erase-buffer))
          (toko-ade-session-ask-questions "thread")
          (with-current-buffer buffer
            (should (string-match-p "First?" (buffer-string)))
            (should (string-match-p "Second?" (buffer-string)))))
      (kill-buffer buffer))))

(ert-deftest toko-ade-session-quoted-reply-is-prepared-not-sent ()
  (let ((buffer (get-buffer-create "*toko reply*")))
    (unwind-protect
        (cl-letf (((symbol-function 'toko-card) (lambda (_) '(:title "Claim" :body "Quoted statement")))
                  ((symbol-function 'toko-thread) (lambda (_) nil))
                  ((symbol-function 'toko-thread-reply) (lambda () nil))
                  ((symbol-function 'toko-thread-send) (lambda () (ert-fail "must not send"))))
          (with-current-buffer buffer (erase-buffer))
          (toko-ade-session-quoted-reply "thread" "quoted")
          (with-current-buffer buffer
            (should (string-match-p (regexp-quote "#+begin_quote") (buffer-string)))
            (should (string-match-p "Quoted statement" (buffer-string)))))
      (kill-buffer buffer))))

(ert-deftest toko-ade-session-privacy-preview-plain-text-works-without-matches ()
  (toko-test--with-db
    (let ((q (toko-card-create :title "Ordinary" :body "hello")))
      (toko-thread-add q nil "question")
      (let ((buf (toko-ade-session-privacy-preview q)))
        (with-current-buffer buf
          (should (string-match-p "no likely secrets found" (buffer-string))))))))

(ert-deftest toko-ade-session-completion-recognizes-at-agent-and-file-tokens ()
  (let ((toko-agents '(("example" :kind plain)))
        (toko-agent-skills '("review"))
)
    (with-temp-buffer
      (org-mode)
      (insert "@ex")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ candidates &rest _) (should (member "@example" candidates)) "@example")))
        (toko-ade-session-complete-at-point))
      (should (equal (buffer-string) "@example"))
      (erase-buffer) (insert "/rev")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ candidates &rest _) (should (member "/review" candidates)) "/review")))
        (toko-ade-session-complete-at-point))
      (should (equal (buffer-string) "/review"))
      (erase-buffer) (insert "file:read")
      (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) "/tmp/readme.org")))
        (toko-ade-session-complete-at-point))
      (should (equal (buffer-string) "file:/tmp/readme.org")))))


(ert-deftest toko-ade-session-preview-is-the-real-send-payload-and-capacity-is-explicit ()
  (toko-test--with-db
    (let* ((q (toko-card-create :title "Question" :body "Need a plan"))
           (a (toko-card-create :title "Answer" :body "Use ERT"))
           (toko-ade-session-model-capacities '(("model-x" . 4))))
      (toko-thread-add q nil "question")
      (toko-thread-add a q "answer" "agent")
      (let* ((ctx (toko-ade-session-context a 'chain "model-x"))
             (preview (toko-ade-session-context-preview a 'chain "model-x")))
        (should (equal (plist-get ctx :prompt) (toko-agent-context-prompt a 'chain)))
        (should (= 4 (plist-get ctx :capacity)))
        (should (plist-get ctx :capacity-warning))
        (should (string-match-p "capacity 4" preview))
        (should (string-match-p "## Follow-up" preview))))))

(ert-deftest toko-ade-session-completion-is-bound-in-reply-composer ()
  (should (eq (lookup-key toko-thread-compose-mode-map (kbd "M-TAB"))
              #'toko-ade-session-complete-at-point)))

(ert-deftest toko-ade-session-handoff-links-selected-evidence ()
  (toko-test--with-db
    (let* ((q (toko-card-create :title "Question" :body "Need review"))
           (evidence (toko-card-create :title "Decision" :body "Use the safe route")))
      (toko-thread-add q nil "question")
      (let* ((note-id (toko-ade-session-handoff q (list evidence)))
             (body (plist-get (toko-card note-id) :body)))
        (should (string-match-p "Selected decisions and evidence" body))
        (should (string-match-p (regexp-quote (format "[[toko:%s][Open card]]" evidence)) body))
        (should (string-match-p "Use the safe route" body))
        (should (equal q (toko-thread-parent note-id)))))))

(ert-deftest toko-ade-session-rewind-forks-at-the-selected-checkpoint ()
  (let (forked)
    (cl-letf (((symbol-function 'toko-thread-chain) (lambda (_) '("old" "latest")))
              ((symbol-function 'toko-card) (lambda (id) (list :title id)))
              ((symbol-function 'completing-read) (lambda (&rest _) "old — old"))
              ((symbol-function 'toko-thread) (lambda (_) nil))
              ((symbol-function 'toko-thread-fork) (lambda (id) (setq forked id))))
      (toko-ade-session-rewind "latest")
      (should (equal forked "old")))))
