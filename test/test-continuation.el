;;; test-continuation.el --- Transcript continuation tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Verify bounded archive reads, context fidelity, and fresh unsent sessions.

;;; Code:

(require 'ert)
(require 'agent-recall)

(defmacro agent-recall-continuation-test--with-file (extension content &rest body)
  "Write CONTENT to FILE with EXTENSION under ROOT, then run BODY."
  (declare (indent 2))
  `(let* ((root (make-temp-file "recall-continuation-" t))
          (file (expand-file-name (concat "archive" ,extension) root)))
     (unwind-protect
         (progn (with-temp-file file (insert ,content)) ,@body)
       (delete-directory root t))))

(ert-deftest recall-continuation-markdown-summary-and-tool-results ()
  "Retain useful text and provenance without requiring a native session ID."
  (agent-recall-continuation-test--with-file ".md"
      (format (concat "---\nagent: Claude Code\nworking_directory: %S\n---\n"
                      "## User (2026-12-01)\nOriginal goal\n"
                      "## Agent (2026-12-01)\nInvestigating\n"
                      "### Tool Call\nImportant tool discovery\n"
                      "## Agent's Thoughts (2026-12-01)\nPrivate thought\n"
                      "## User (2026-12-02)\nNext request\n"
                      "## Agent (2026-12-02)\nLatest response\n") root)
    (with-temp-file (agent-recall--summary-file file) (insert "Cached overview"))
    (set-file-times (agent-recall--summary-file file) (seconds-to-time 1))
    (let* ((context (agent-recall--continuation-context file))
           (prompt (plist-get context :prompt)))
      (should (equal root (plist-get context :directory)))
      (dolist (text (list file "Claude Code" "Cached overview" "may be stale"
                         "Important tool discovery" "Next request" "Latest response"
                         "Next task"))
        (should (string-match-p (regexp-quote text) prompt)))
      (should (= 2 (length (split-string prompt "Original goal"))))
      (should-not (string-match-p "Private thought" prompt))
      (should-not (get-file-buffer file)))))

(ert-deftest recall-continuation-org-and-code-headings ()
  "Read Org properties and avoid treating source examples as messages."
  (agent-recall-continuation-test--with-file ".org"
      (format (concat "#+TITLE: Archive\n#+PROPERTY: Agent Codex\n"
                      "#+PROPERTY: Working_Directory %s\n"
                      "** User\n#+begin_quote\nOriginal Org request\n#+end_quote\n"
                      "** Assistant\n#+begin_src org\n** User\nExample heading\n#+end_src\n"
                      "*** Tool Call\nRelevant Org output\n"
                      "** User\nContinue Org work\n") root)
    (let* ((text (with-temp-buffer (insert-file-contents file) (buffer-string)))
           (messages (agent-recall--continuation-messages text t))
           (context (agent-recall--continuation-context file)))
      (should (equal '("User" "Assistant" "User") (mapcar #'car messages)))
      (should (equal root (plist-get context :directory)))
      (should (string-match-p "Original Org request" (plist-get context :prompt)))
      (should (string-match-p "Relevant Org output" (plist-get context :prompt))))))

(ert-deftest recall-continuation-markdown-fenced-headings ()
  "Code examples must not split the surrounding message."
  (let ((messages (agent-recall--continuation-messages
                   (concat "## User\nActual request\n"
                           "## Agent\n````markdown\n## User\nExample\n```\n````\n"
                           "## Assistant\nActual answer\n") nil)))
    (should (equal '("User" "Agent" "Assistant") (mapcar #'car messages)))
    (should (string-match-p "Example" (cdr (nth 1 messages))))))

(ert-deftest recall-continuation-crlf-and-utf8-window-edges ()
  "Recognize CRLF headings and preserve Unicode at partial byte boundaries."
  (agent-recall-continuation-test--with-file ".md" ""
    (let ((coding-system-for-write 'utf-8-dos))
      (with-temp-file file (insert "## User\nUnicode goal λ😀\n## Agent\nAnswer\n")))
    (let ((prompt (plist-get (agent-recall--continuation-context file) :prompt)))
      (should (string-match-p "Unicode goal λ😀" prompt))
      (should (string-match-p "Answer" prompt)))
    (with-temp-file file (insert "😀😀END😀"))
    (let ((excerpt (agent-recall--continuation-read file 1 12)))
      (should (equal "😀END" excerpt)))))

(ert-deftest recall-continuation-large-file-bounded-reads-and-unicode ()
  "Multi-megabyte archives and summaries never enter a visited buffer."
  (agent-recall-continuation-test--with-file ".md"
      (concat "**Agent:** Claude\n\n---\n## User\nOriginal request\n## Agent\n"
              (make-string (* 3 1024 1024) ?x)
              "\n## User\nOld recent request\n## Agent\nOld recent answer\n"
              "## User\nLatest request 日本語\n## Agent\n"
              (apply #'concat (make-list 2000 "😀λ\0")) "LATEST END\n")
    (with-temp-file (agent-recall--summary-file file)
      (insert "Overview\n" (make-string (* 2 1024 1024) ?s)))
    (let* ((agent-recall-continuation-context-max-bytes 4096)
           (agent-recall-continuation-recent-messages 2)
           (reader (symbol-function 'insert-file-contents))
           (before (file-attributes file))
           reads context)
      (cl-letf (((symbol-function 'find-file-noselect)
                 (lambda (&rest _) (ert-fail "Visited an archive")))
                ((symbol-function 'insert-file-contents)
                 (lambda (source &optional visit beg end replace)
                   (should (integerp beg))
                   (should (integerp end))
                   (should (<= (- end beg) (* 4 agent-recall-continuation-context-max-bytes)))
                   (push (- end beg) reads)
                   (funcall reader source visit beg end replace))))
        (setq context (agent-recall--continuation-context file)))
      (let ((prompt (plist-get context :prompt)))
        (should (<= (string-bytes prompt) agent-recall-continuation-context-max-bytes))
        (should (<= (apply #'+ reads) (* 9 agent-recall-continuation-context-max-bytes)))
        (should (string-match-p "Overview" prompt))
        (should (string-match-p "Original request" prompt))
        (should (string-match-p "Latest request 日本語" prompt))
        (should (string-match-p "LATEST END" prompt))
        (should (string-match-p "excerpt omitted" prompt))
        (should-not (string-match-p "Old recent request" prompt))
        (should-not (string-match-p "\0" prompt))
        (should-not (seq-some (lambda (char) (eq (char-charset char) 'eight-bit)) prompt)))
      (should (equal (file-attribute-modification-time before)
                     (file-attribute-modification-time (file-attributes file))))
      (should (= (file-attribute-size before)
                 (file-attribute-size (file-attributes file))))
      (should-not (get-file-buffer file)))))

(ert-deftest recall-continuation-giant-message-tail-is-labelled ()
  "A window inside a giant tool output remains useful and visibly partial."
  (agent-recall-continuation-test--with-file ".md"
      (concat "## User\nInitial task\n## Agent\n### Tool Call\n"
              (make-string (* 1024 1024) ?x) "FINAL TOOL RESULT\n")
    (let* ((agent-recall-continuation-context-max-bytes 2048)
           (prompt (plist-get (agent-recall--continuation-context file) :prompt)))
      (should (<= (string-bytes prompt) 2048))
      (should (string-match-p "Partial transcript tail" prompt))
      (should (string-match-p "FINAL TOOL RESULT" prompt)))))

(ert-deftest recall-continuation-no-messages-and-disabled-recent ()
  "Handle empty archives and an explicit request to omit recent messages."
  (agent-recall-continuation-test--with-file ".md" ""
    (let ((prompt (plist-get (agent-recall--continuation-context file) :prompt)))
      (should (string-match-p "Original request not found" prompt))
      (should (string-match-p "No recent messages found" prompt))))
  (agent-recall-continuation-test--with-file ".md" "## User\nGoal\n## Agent\nAnswer\n"
    (let* ((agent-recall-continuation-recent-messages 0)
           (prompt (plist-get (agent-recall--continuation-context file) :prompt)))
      (should (string-match-p "Recent messages disabled" prompt))
      (should-not (string-match-p "Answer" prompt)))))

(ert-deftest recall-continuation-fresh-agent-exact-directory-unsent-prompt ()
  "Choose a different agent and leave its new prompt editable and unsent."
  (agent-recall-continuation-test--with-file ".md"
      (format "**Agent:** Claude\n**Working Directory:** %s\n\n---\n## User\nGoal\n" root)
    (let ((shell (generate-new-buffer " *recall-continuation-shell*"))
          (config '((:identifier . codex)))
          started inserted displayed)
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-select-config) (lambda (&rest _) config))
                    ((symbol-function 'agent-shell--start)
                     (lambda (&rest args) (setq started args) shell))
                    ((symbol-function 'agent-recall--resolve-session-id)
                     (lambda (&rest _) (ert-fail "Looked up a native session")))
                    ((symbol-function 'agent-recall-metadata)
                     (lambda (&rest _) (ert-fail "Reused native preferences")))
                    ((symbol-function 'read-directory-name)
                     (lambda (&rest _) (ert-fail "Ignored original directory")))
                    ((symbol-function 'agent-recall--display-buffer)
                     (lambda (buffer) (should (eq buffer shell)) (setq displayed t)))
                    ((symbol-function 'agent-shell-insert)
                     (lambda (&rest args) (should displayed) (setq inserted args))))
            (should (eq shell (agent-recall-continue-from-transcript file)))
            (should (equal config (plist-get started :config)))
            (should (equal (file-name-as-directory root) (plist-get started :cwd)))
            (should (eq 'new (plist-get started :session-strategy)))
            (should (plist-get started :new-session))
            (should-not (plist-member started :session-id))
            (should-not (plist-get inserted :submit))
            (should (eq shell (plist-get inserted :shell-buffer)))
            (should (string-match-p (regexp-quote file) (plist-get inserted :text)))
            (should (equal file (buffer-local-value 'agent-recall--continuation-source-file shell)))
            (should-not (get-file-buffer file)))
        (kill-buffer shell)))))

(ert-deftest recall-continuation-directory-override-and-missing-directory ()
  "Prompt for missing working directories and allow explicit overrides."
  (dolist (header '("" "**Working Directory:** /nonexistent/recall-directory\n"))
    (agent-recall-continuation-test--with-file ".md" (concat header "\n---\n## User\nGoal\n")
      (let ((shell (generate-new-buffer " *recall-continuation-directory*")) asked)
        (unwind-protect
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) (setq asked t) root))
                      ((symbol-function 'agent-shell-select-config) (lambda (&rest _) 'config))
                      ((symbol-function 'agent-shell--start)
                       (lambda (&rest args)
                         (should (equal (file-name-as-directory root) (plist-get args :cwd))) shell))
                      ((symbol-function 'agent-recall--display-buffer) #'ignore)
                      ((symbol-function 'agent-shell-insert) #'ignore))
              (agent-recall-continue-from-transcript file)
              (should asked)
              (setq asked nil)
              (with-temp-file file
                (insert (format "**Working Directory:** %s\n\n---\n## User\nGoal\n" root)))
              (agent-recall-continue-from-transcript file t)
              (should asked))
          (kill-buffer shell))))))

(ert-deftest recall-continuation-invalid-input-and-cancel ()
  "Reject invalid input before launching, and respect agent selection cancel."
  (should-error (agent-recall-continue-from-transcript "/nonexistent/recall.md") :type 'user-error)
  (agent-recall-continuation-test--with-file ".md"
      (format "**Working Directory:** %s\n\n---\n## User\nGoal\n" root)
    (let ((agent-recall-continuation-context-max-bytes 64))
      (should-error (agent-recall--continuation-context file) :type 'user-error))
    (cl-letf (((symbol-function 'agent-shell-select-config) (lambda (&rest _) nil))
              ((symbol-function 'agent-shell--start)
               (lambda (&rest _) (ert-fail "Launched after cancelling"))))
      (should-error (agent-recall-continue-from-transcript file) :type 'user-error))))

(ert-deftest recall-continuation-embark-and-transcript-bindings ()
  "Offer continuation even for transcripts without a native session ID."
  (should (eq (lookup-key agent-recall-transcript-mode-map (kbd "n"))
              #'agent-recall-continue-from-transcript))
  (should (eq (lookup-key agent-recall-transcript-embark-map (kbd "n"))
              #'agent-recall-embark-continue))
  (let* ((file "/tmp/transcript-without-id.md")
         (candidate (agent-recall--make-candidate "Archive" file nil 'browse)) called)
    (cl-letf (((symbol-function 'agent-recall-continue-from-transcript)
               (lambda (source) (setq called source))))
      (agent-recall-embark-continue candidate)
      (should (equal file called))))
  (with-temp-buffer
    (should (string-match-p "Continue with agent" (agent-recall--header-line nil)))))

(provide 'test-continuation)
;;; test-continuation.el ends here
