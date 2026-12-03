;;; test-resume-integration.el --- Installed ACP resume tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise the installed agent-shell transport, bootstrap, replay and file
;; writes with a disposable Python ACP peer.  No network or model is used.

;;; Code:

(require 'ert)
(require 'agent-recall)

(defconst agent-recall-resume-test--peer
  (expand-file-name "fixtures/resume-acp.py"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun agent-recall-resume-test--wait (predicate)
  "Wait at most five seconds for PREDICATE while servicing ACP and timers."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (should (funcall predicate))))

(defmacro agent-recall-resume-test--with-peer (mode &rest body)
  "Run BODY against a disposable ACP peer in MODE."
  (declare (indent 1))
  `(progn
     (skip-unless (and (executable-find "python3") (fboundp 'agent-shell-initialized-p)))
     (let* ((root (make-temp-file "recall-resume-acp-" t))
            (directory (file-name-as-directory (expand-file-name "code" root)))
            (user-emacs-directory (file-name-as-directory (expand-file-name "emacs" root)))
            (shell-maker-root-path user-emacs-directory)
            (agent-shell-show-welcome-message nil)
            (agent-shell-inhibit-system-sleep nil)
            (agent-shell-chat-mode-enabled nil)
            (agent-shell-session-restore-verbosity 'full)
            (agent-shell-cwd-function (lambda () (ert-fail "Explicit directory was ignored")))
            (agent-shell-mode-hook nil)
            (agent-recall-restore-functions nil)
            (agent-recall-resume-restore-preferences t)
            (agent-recall-resume-continue-transcript t)
            (log (expand-file-name "requests.jsonl" root))
            (file (expand-file-name "archive.md" root))
            (original "# Archived transcript\n\nPrevious conversation\n")
            (config (agent-shell-make-agent-config
                     :identifier 'recall-fixture :buffer-name "Recall fixture"
                     :mode-line-name "Recall fixture" :shell-prompt "Fixture> "
                     :shell-prompt-regexp "Fixture> "
                     :client-maker
                     (lambda (buffer)
                       (acp-make-client :context-buffer buffer :command (executable-find "python3")
                                        :command-params (list agent-recall-resume-test--peer ,mode log)))))
            operation shell restored callbacks)
       (make-directory directory t)
       (make-directory user-emacs-directory t)
       (with-temp-file file (insert original))
       (unwind-protect
           (progn ,@body)
         (when operation (agent-recall-resume-cancel operation))
         (when (buffer-live-p shell)
           (with-current-buffer shell
             (set-buffer-modified-p nil)
             (let ((kill-buffer-query-functions nil)) (kill-buffer shell))))
         (delete-directory root t)))))

(defun agent-recall-resume-test--requests (log)
  "Read the fixture's JSON requests from LOG as alists."
  (with-temp-buffer
    (insert-file-contents log)
    (mapcar (lambda (line) (json-parse-string line :object-type 'alist))
            (split-string (buffer-string) "\n" t))))

(ert-deftest recall-resume-installed-load-replays-before-archive-attachment ()
  (dolist (mode '("load" "empty-load"))
    (agent-recall-resume-test--with-peer mode
      (setq agent-recall-restore-functions
            (list (lambda (metadata buffer)
                    (should (agent-shell-initialized-p :shell-buffer buffer))
                    (should (equal "native-session" (agent-shell-session-id :shell-buffer buffer)))
                    (push (alist-get 'custom metadata) restored))))
      (setq operation (agent-recall-resume-session
                       :session-id "native-session" :config config :directory directory
                       :transcript-file file :metadata '((custom . restored))
                       :on-success (lambda (_) (push 'success callbacks)) :timeout 4)
            shell (agent-recall-resume-operation-buffer operation))
      (agent-recall-resume-test--wait (lambda () callbacks))
      (should (eq 'succeeded (agent-recall-resume-operation-status operation)))
      (should (equal '(restored) restored))
      (should (equal directory (buffer-local-value 'default-directory shell)))
      (should (equal file (buffer-local-value 'agent-shell--transcript-file shell)))
      (should (equal original (with-temp-buffer (insert-file-contents file) (buffer-string))))
      (let* ((requests (agent-recall-resume-test--requests log))
             (load (seq-find (lambda (r) (equal "session/load" (alist-get 'method r))) requests)))
        (should load)
        (should (file-equal-p directory (map-nested-elt load '(params cwd))))
        (should-not (seq-find (lambda (r) (equal "session/prompt" (alist-get 'method r))) requests)))
      (unless (equal mode "empty-load")
        (should (with-current-buffer shell (string-match-p "OLD USER PROMPT" (buffer-string)))))
      (with-current-buffer shell
        (agent-shell--append-transcript :text "NEW MESSAGE\n" :file-path agent-shell--transcript-file))
      (should (equal (concat original "NEW MESSAGE\n")
                     (with-temp-buffer (insert-file-contents file) (buffer-string)))))))

(ert-deftest recall-resume-installed-resume-preferences-and-transcript-free ()
  (agent-recall-resume-test--with-peer "resume"
    (setq agent-shell-session-restore-verbosity 'minimal)
    (setq operation (agent-recall-resume-session
                     :session-id "native-session" :config config :directory directory
                     :metadata '((model . "model-b") (permission-mode . "auto") (effort . "high"))
                     :on-success (lambda (_) (push 'success callbacks)) :timeout 4)
          shell (agent-recall-resume-operation-buffer operation))
    (agent-recall-resume-test--wait (lambda () callbacks))
    (agent-recall-resume-test--wait
     (lambda () (seq-find (lambda (r) (equal "session/set_config_option" (alist-get 'method r)))
                         (agent-recall-resume-test--requests log))))
    (should (eq 'succeeded (agent-recall-resume-operation-status operation)))
    (should (equal "native-session" (agent-shell-session-id :shell-buffer shell)))
    (should-not (equal file (buffer-local-value 'agent-shell--transcript-file shell)))
    (let ((methods (mapcar (lambda (r) (alist-get 'method r)) (agent-recall-resume-test--requests log))))
      (should (member "session/resume" methods))
      (should (member "session/set_model" methods))
      (should (member "session/set_mode" methods))
      (should-not (member "session/prompt" methods)))))

(ert-deftest recall-resume-installed-failures-and-fallback-retain-archive ()
  (dolist (case '(("unsupported" . unsupported) ("missing" . different-session)
                  ("init-error" . agent-error)))
    (agent-recall-resume-test--with-peer (car case)
      (setq agent-recall-restore-functions (list (lambda (&rest _) (push t restored))))
      (setq operation (agent-recall-resume-session
                       :session-id "native-session" :config config :directory directory
                       :transcript-file file :metadata '((custom . saved))
                       :on-failure (lambda (_) (push 'failed callbacks)) :timeout 4)
            shell (agent-recall-resume-operation-buffer operation))
      (agent-recall-resume-test--wait (lambda () callbacks))
      (should (eq (cdr case) (plist-get (agent-recall-resume-operation-error operation) :reason)))
      (unless (eq (cdr case) 'agent-error)
        (agent-recall-resume-test--wait (lambda () (agent-shell-initialized-p :shell-buffer shell)))
        (should (equal "fallback-native-id" (agent-shell-session-id :shell-buffer shell))))
      (should-not restored)
      (should-not (equal file (buffer-local-value 'agent-shell--transcript-file shell)))
      (should (equal original (with-temp-buffer (insert-file-contents file) (buffer-string)))))))

(ert-deftest recall-resume-installed-cancel-ignores-late-success ()
  (agent-recall-resume-test--with-peer "slow"
    (setq operation (agent-recall-resume-session
                     :session-id "native-session" :config config :directory directory
                     :transcript-file file :on-failure (lambda (_) (push 'cancelled callbacks)))
          shell (agent-recall-resume-operation-buffer operation))
    (agent-recall-resume-cancel operation)
    (agent-recall-resume-test--wait (lambda () (agent-shell-initialized-p :shell-buffer shell)))
    (should (equal '(cancelled) callbacks))
    (should (eq 'cancelled (agent-recall-resume-operation-status operation)))
    (should-not (equal file (buffer-local-value 'agent-shell--transcript-file shell)))))

(ert-deftest recall-resume-installed-timeout-and-shell-close ()
  (dolist (close '(t nil))
    (agent-recall-resume-test--with-peer "stalled"
      (setq operation (agent-recall-resume-session
                       :session-id "native-session" :config config :directory directory
                       :transcript-file file :timeout 0.1
                       :on-failure (lambda (_) (push 'failed callbacks)))
            shell (agent-recall-resume-operation-buffer operation))
      (when close
        (with-current-buffer shell
          (let ((kill-buffer-query-functions nil)) (kill-buffer shell))))
      (agent-recall-resume-test--wait (lambda () callbacks))
      (should (eq (if close 'shell-closed 'timeout)
                  (plist-get (agent-recall-resume-operation-error operation) :reason)))
      (should-not (agent-recall-resume-operation-subscription operation))
      (should-not (agent-recall-resume-operation-timer operation))
      (should (equal original (with-temp-buffer (insert-file-contents file) (buffer-string)))))))

(ert-deftest recall-continuation-installed-new-session-with-editable-context ()
  "Continue in a fresh session, including viewport mode, without sending."
  (dolist (viewport '(nil t))
    (agent-recall-resume-test--with-peer "resume"
      (let ((agent-shell-prefer-viewport-interaction viewport)
            ;; A custom path function must never append to the source archive.
            (agent-shell-transcript-file-path-function (lambda () file)))
        (setq original
              (format (concat "**Agent:** A different agent\n"
                              "**Working Directory:** %s\n\n---\n"
                              "## User\nARCHIVED REQUEST\n## Agent\nARCHIVED ANSWER\n")
                      directory))
        (with-temp-file file (insert original))
        (save-window-excursion
          (cl-letf (((symbol-function 'agent-shell-select-config) (lambda (&rest _) config)))
            (setq shell (agent-recall-continue-from-transcript file)))
          (agent-recall-resume-test--wait
           (lambda () (agent-shell-initialized-p :shell-buffer shell)))
          (let ((draft (if viewport
                           (agent-shell-viewport--buffer :shell-buffer shell :existing-only t)
                         shell)))
            (agent-recall-resume-test--wait
             (lambda ()
               (with-current-buffer draft
                 (string-match-p "ARCHIVED REQUEST" (buffer-string)))))
            (with-current-buffer draft
              (should-not buffer-read-only)
              (should (string-match-p "ARCHIVED ANSWER" (buffer-string)))
              (should (string-match-p (regexp-quote file) (buffer-string))))
            (when viewport
              (with-current-buffer draft (set-buffer-modified-p nil))
              (let ((agent-shell-viewport--clean-up nil)) (kill-buffer draft))))
          (let ((methods (mapcar (lambda (r) (alist-get 'method r))
                                 (agent-recall-resume-test--requests log))))
            (should (member "session/new" methods))
            (dolist (method '("session/load" "session/resume" "session/prompt"))
              (should-not (member method methods))))
          (with-current-buffer shell
            (should (equal file agent-recall--continuation-source-file))
            (should (equal directory default-directory))
            (should-not (equal file agent-shell--transcript-file))
            (agent-shell--append-transcript :text "NEW CONVERSATION TEXT\n"
                                            :file-path agent-shell--transcript-file)
            (should (string-match-p "NEW CONVERSATION TEXT"
                                    (with-temp-buffer
                                      (insert-file-contents
                                       (buffer-local-value 'agent-shell--transcript-file shell))
                                      (buffer-string)))))
          (should (equal original
                         (with-temp-buffer (insert-file-contents file) (buffer-string)))))))))

(provide 'test-resume-integration)
;;; test-resume-integration.el ends here
